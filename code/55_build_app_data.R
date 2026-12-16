## 55_build_app_data.R ----
##
## National, state, and district summaries for the state explorer web app.
##
## Inputs:
##    - data/geo_sample.parquet
##    - data/state_did_estimates.parquet
##    - data/state_did_heterogeneity.parquet
##    - data/model_objects/did_forest_q.rds
## Outputs:
##    - webapp/data/national.json
##    - webapp/data/states.json
##    - webapp/data/districts.json

## Imports ----
library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(jsonlite)
library(arrow)
library(fs)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "utils_state_app.R"))

## Constants ----
GRID <- -30:120
MIN_RATE_N <- 10L
MIN_ECDF_N <- 30L
OUT_DIR <- here::here("webapp", "data")
GEO_NAMES <- tibble::tibble(
    code = c(datasets::state.abb, "DC"),
    name = c(datasets::state.name, "District of Columbia")
)
META <- list(
    data_vintage = "At-publication sample, January 2013 to June 2026",
    district_pull_date = "2026-12-16",
    code_tag = "state-explorer-v1",
    build_date = as.character(Sys.Date()),
    min_rate_n = MIN_RATE_N,
    min_ecdf_n = MIN_ECDF_N
)

## Helper functions ----
## Wilson intervals (percent scale), blanked below the minimum n.
add_wilson <- function(count_df) {
    wilson <- purrr::map2(count_df$k, count_df$n, calculate_wilson)
    count_df |>
        dplyr::mutate(
            p = purrr::map_dbl(wilson, \(w) w[["p"]]),
            lower = purrr::map_dbl(wilson, \(w) w[["lower"]]),
            upper = purrr::map_dbl(wilson, \(w) w[["upper"]]),
            dplyr::across(c(p, lower, upper), \(x) {
                dplyr::if_else(n < MIN_RATE_N, NA_real_, x)
            })
        )
}

label_group <- function(flag01) {
    dplyr::if_else(flag01 == 1, "flagged", "unflagged")
}

label_period <- function(post) {
    dplyr::if_else(post == 1, "2025-2026", "2013-2024")
}

build_header <- function(geo_df) {
    post_flag_df <- dplyr::filter(geo_df, flag01 == 1, post == 1)
    post_unflag_df <- dplyr::filter(geo_df, flag01 == 0, post == 1)
    institution_n <- table(post_flag_df$org_ipf_code)

    list(
        grants = dplyr::n_distinct(geo_df$core),
        continuations = nrow(geo_df),
        flagged_grants = dplyr::n_distinct(geo_df$core[geo_df$flag01 == 1]),
        unflagged_grants = dplyr::n_distinct(geo_df$core[geo_df$flag01 == 0]),
        flagged_grants_post = dplyr::n_distinct(post_flag_df$core),
        flagged_post = nrow(post_flag_df),
        flagged_post_late = sum(post_flag_df$late30),
        unflagged_post = nrow(post_unflag_df),
        unflagged_post_late = sum(post_unflag_df$late30),
        flagged_post_dollars = sum(post_flag_df$next_amount, na.rm = TRUE),
        flagged_post_late_dollars = sum(
            post_flag_df$next_amount[post_flag_df$late30 == 1],
            na.rm = TRUE
        ),
        institutions_flagged_post = length(institution_n),
        largest_institution_share = if (length(institution_n)) {
            max(institution_n) / nrow(post_flag_df)
        } else {
            NA_real_
        }
    )
}

build_ecdf <- function(geo_df) {
    series_df <- dplyr::bind_rows(
        dplyr::transmute(geo_df, series = as.character(budget_year), gap),
        geo_df |>
            dplyr::filter(budget_year < 2025) |>
            dplyr::transmute(series = "2013-2024", gap)
    )

    series_df |>
        dplyr::summarize(gap = list(sort(gap)), .by = series) |>
        dplyr::arrange(series) |>
        purrr::pmap(\(series, gap) {
            enough <- length(gap) >= MIN_ECDF_N
            list(
                series = series,
                n = length(gap),
                median = if (enough) stats::median(gap) else NA_real_,
                cum = if (enough) findInterval(GRID, gap) else NULL
            )
        })
}

build_trend <- function(geo_df, period_col) {
    geo_df |>
        dplyr::mutate(
            period = as.character(.data[[period_col]]),
            grp = label_group(flag01)
        ) |>
        dplyr::summarize(
            n = dplyr::n(),
            k = sum(late30),
            .by = c(period, grp)
        ) |>
        add_wilson() |>
        dplyr::arrange(period, grp)
}

## Dollars are the continuation's own award; a few have no amount.
build_twobytwo <- function(geo_df) {
    labeled_df <- geo_df |>
        dplyr::mutate(
            period = label_period(post),
            grp = label_group(flag01)
        )

    dplyr::bind_rows(
        labeled_df,
        dplyr::mutate(labeled_df, grp = "all")
    ) |>
        dplyr::summarize(
            n = dplyr::n(),
            k = sum(late30),
            dollars = sum(next_amount, na.rm = TRUE),
            late_dollars = sum(next_amount[late30 == 1], na.rm = TRUE),
            no_amount = sum(is.na(next_amount)),
            .by = c(grp, period)
        ) |>
        add_wilson() |>
        dplyr::arrange(grp, period)
}

calculate_unadjusted_did <- function(twobytwo_df) {
    p <- stats::setNames(
        twobytwo_df$p,
        paste(twobytwo_df$grp, twobytwo_df$period)
    )
    cells <- c(
        "flagged 2025-2026",
        "flagged 2013-2024",
        "unflagged 2025-2026",
        "unflagged 2013-2024"
    )
    if (!all(cells %in% names(p)) || anyNA(p[cells])) {
        return(NA_real_)
    }
    (p[[cells[1]]] - p[[cells[2]]]) - (p[[cells[3]]] - p[[cells[4]]])
}

build_topic <- function(geo_df) {
    geo_df |>
        dplyr::filter(grp %in% c("off", "on")) |>
        dplyr::mutate(grp = as.character(grp), period = label_period(post)) |>
        dplyr::summarize(
            grants = dplyr::n_distinct(core),
            n = dplyr::n(),
            k = sum(late30),
            .by = c(grp, period)
        ) |>
        add_wilson() |>
        dplyr::arrange(grp, period)
}


build_geo_summary <- function(geo_df, code, name, estimate_row) {
    twobytwo_df <- build_twobytwo(geo_df)
    list(
        code = code,
        name = name,
        eligible = nrow(estimate_row) == 1,
        header = build_header(geo_df),
        ecdf = build_ecdf(geo_df),
        trend_quarter = build_trend(geo_df, "budget_quarter"),
        trend_year = build_trend(geo_df, "budget_year"),
        twobytwo = twobytwo_df,
        unadjusted_did = calculate_unadjusted_did(twobytwo_df),
        table1 = build_table1(geo_df),
        topic = build_topic(geo_df),
        estimate = if (nrow(estimate_row) == 1) {
            as.list(estimate_row)
        } else {
            NULL
        }
    )
}

build_district <- function(district_df) {
    period_df <- district_df |>
        dplyr::mutate(
            period = label_period(post),
            grp = label_group(flag01)
        ) |>
        dplyr::summarize(
            n = dplyr::n(),
            k = sum(late30),
            .by = c(period, grp)
        ) |>
        tidyr::complete(
            period = c("2013-2024", "2025-2026"),
            grp = c("flagged", "unflagged"),
            fill = list(n = 0L, k = 0L)
        ) |>
        add_wilson() |>
        dplyr::mutate(
            show = min(n) >= MIN_RATE_N,
            dplyr::across(c(p, lower, upper), \(x) {
                dplyr::if_else(show, x, NA_real_)
            }),
            .by = period
        ) |>
        dplyr::select(-show) |>
        dplyr::arrange(grp, period)

    list(
        district = district_df$cong_dist[1],
        state = district_df$geo[1],
        institutions = dplyr::n_distinct(district_df$org_ipf_code),
        grants = dplyr::n_distinct(district_df$core),
        flagged_grants = dplyr::n_distinct(
            district_df$core[district_df$flag01 == 1]
        ),
        unflagged_grants = dplyr::n_distinct(
            district_df$core[district_df$flag01 == 0]
        ),
        rates = period_df
    )
}

write_app_json <- function(x, file_name) {
    jsonlite::write_json(
        x,
        here::here(OUT_DIR, file_name),
        auto_unbox = TRUE,
        digits = NA,
        na = "null",
        null = "null"
    )
}

## Data ----
geo_df <- arrow::read_parquet(here::here("data", "geo_sample.parquet"))
state_estimates <- arrow::read_parquet(
    here::here("data", "state_did_estimates.parquet")
) |>
    dplyr::mutate(dplyr::across(c(estimate, se, lower, upper), \(x) 100 * x))
heterogeneity <- arrow::read_parquet(
    here::here("data", "state_did_heterogeneity.parquet")
)
national_m9 <- readRDS(
    here::here("data", "model_objects", "did_forest_q.rds")
)$s09$coeftable["flag01:post", ]

## National ----
critical_value <- stats::qnorm(0.975)
national <- c(
    build_geo_summary(geo_df, "US", "United States", state_estimates[0, ]),
    list(
        meta = META,
        m9 = list(
            estimate = 100 * national_m9[["Estimate"]],
            lower = 100 * (national_m9[["Estimate"]] -
                critical_value * national_m9[["Std. Error"]]),
            upper = 100 * (national_m9[["Estimate"]] +
                critical_value * national_m9[["Std. Error"]])
        ),
        heterogeneity = as.list(heterogeneity)
    )
)

## States ----
states <- purrr::map2(GEO_NAMES$code, GEO_NAMES$name, \(code, name) {
    build_geo_summary(
        dplyr::filter(geo_df, geo == code),
        code,
        name,
        dplyr::filter(state_estimates, geo == code) |> dplyr::select(-geo)
    )
})

## Districts ----
districts <- geo_df |>
    dplyr::filter(!is.na(cong_dist)) |>
    dplyr::arrange(cong_dist) |>
    dplyr::group_split(cong_dist) |>
    purrr::map(build_district)

## Save ----
fs::dir_create(OUT_DIR)
write_app_json(national, "national.json")
write_app_json(states, "states.json")
write_app_json(districts, "districts.json")