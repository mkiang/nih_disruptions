## 53_build_geo_sample.R ----
##
## Analytic sample with state, congressional district, topic group, and the
## award amount of each continuation.
##
## Inputs:
##    - data/analytic_sample.parquet
##    - data/org_geography.parquet
##    - data/cong_dist.parquet
##    - data/topic_labels.parquet
##    - data/segments.parquet
## Outputs:
##    - data/geo_sample.parquet

## Imports ----
library(dplyr)
library(lubridate)
library(arrow)
library(here)
source(here::here("code", "utils.R"))

## Constants ----
GEO_CODES <- c(datasets::state.abb, "DC")
AT_LARGE <- c("AK", "DE", "ND", "SD", "VT", "WY")
OUT_PQ <- here::here("data", "geo_sample.parquet")

## Data ----
org_geography <- arrow::read_parquet(
    here::here("data", "org_geography.parquet")
)
cong_dist_df <- arrow::read_parquet(
    here::here("data", "cong_dist.parquet"),
    col_select = c("appl_id", "cong_dist")
)
topic_labels <- arrow::read_parquet(
    here::here("data", "topic_labels.parquet")
) |>
    dplyr::transmute(core = row_id, label)

## Continuations recovered from other award types have no amount.
continuation_amounts <- arrow::read_parquet(
    here::here("data", "segments.parquet"),
    col_select = c("core", "bstart", "award_type", "amount")
) |>
    dplyr::filter(award_type == "5") |>
    dplyr::summarize(
        next_amount = sum(amount),
        .by = c(core, bstart)
    )

## Processing ----
## Each institution gets its most common reported district.
institution_district <- org_geography |>
    dplyr::inner_join(cong_dist_df, by = "appl_id") |>
    dplyr::filter(!is.na(cong_dist), cong_dist != "not_returned") |>
    dplyr::count(org_ipf_code, cong_dist) |>
    dplyr::slice_max(n, n = 1, with_ties = FALSE, by = org_ipf_code) |>
    dplyr::select(org_ipf_code, cong_dist)

geo_sample <- arrow::read_parquet(
    here::here("data", "analytic_sample.parquet")
) |>
    dplyr::left_join(
        org_geography,
        by = "appl_id",
        relationship = "one-to-one"
    ) |>
    dplyr::left_join(
        institution_district,
        by = "org_ipf_code",
        relationship = "many-to-one"
    ) |>
    dplyr::left_join(
        topic_labels,
        by = "core",
        relationship = "many-to-one"
    ) |>
    dplyr::left_join(
        continuation_amounts,
        by = c("core", "next_bstart" = "bstart"),
        relationship = "many-to-one"
    ) |>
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
        geo = dplyr::if_else(
            org_country == "UNITED STATES" & org_state %in% GEO_CODES,
            org_state,
            "XX",
            missing = "XX"
        ),
        ## RePORTER omits the state from a few codes and reports an at-large
        ## district for one institution in a state without one.
        cong_dist = dplyr::case_when(
            geo == "XX" ~ NA_character_,
            startsWith(cong_dist, "-") ~ paste0(geo, cong_dist),
            endsWith(cong_dist, "-00") & !geo %in% AT_LARGE ~ NA_character_,
            .default = cong_dist
        )
    ) |>
    dplyr::select(
        appl_id,
        core,
        budget_year,
        budget_quarter,
        gap,
        amount,
        next_amount,
        ic,
        activity,
        fl_noidx_any,
        label,
        grp,
        late30,
        flag01,
        yr,
        qoy,
        yq,
        post,
        geo,
        org_ipf_code,
        cong_dist
    )

## Save ----
arrow::write_parquet(geo_sample, OUT_PQ)