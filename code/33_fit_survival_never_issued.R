## 33_fit_survival_never_issued.R ----
##
## Time to continuation issuance among at-risk segments, estimated by
## Kaplan-Meier so that the recent cohorts' short follow-up is treated as
## censoring rather than as never-issuance.
##
## Input:  data/cohort_flagged.parquet
##         data/grant_text_segments.parquet
##         data/analytic_base.parquet
## Output: data/model_objects/sens_never_issued_km.rds
##         data/sens_never_issued_km.parquet
##         data/sens_never_issued_km_milestones.parquet

## Imports ----
library(dplyr)
library(lubridate)
library(survival)
library(broom)
library(stringr)
library(arrow)
library(tibble)
library(fs)
library(here)
source(here::here("code", "utils.R"))

## Constants ----
## FY2012 is a truncated cohort year so start in 2013
DUE_FLOOR <- as.Date("2013-01-01")
MILESTONES <- c(90, 180, 365)
COHORT_LEVELS <- c("2013-2024", "2025", "2026")
EXPOSURE_LEVELS <- c("Not flagged", "Flagged")

## Infrastructure ----
fs::dir_create(here::here("data", "model_objects"))

## Data ----
program_officials <- arrow::read_parquet(
    here::here("data", "grant_text_segments.parquet"),
    col_select = c("appl_id", "prog_off")
) |>
    dplyr::mutate(appl_id = as.character(appl_id))

pull_date <- arrow::read_parquet(
    here::here("data", "analytic_base.parquet"),
    col_select = "next_notice_date"
) |>
    dplyr::pull(next_notice_date) |>
    max(na.rm = TRUE)

at_risk <- arrow::read_parquet(here::here("data", "cohort_flagged.parquet")) |>
    dplyr::filter(
        is_primary_mech(activity),
        committed_more,
        !is_competing,
        has_text,
        due_date >= DUE_FLOOR
    ) |>
    dplyr::mutate(appl_id = as.character(appl_id)) |>
    dplyr::left_join(program_officials, by = "appl_id") |>
    dplyr::filter(!is.na(prog_off))

## Processing ----
## Continuations issued on or before their due date enter events at time 0.
at_risk <- at_risk |>
    dplyr::mutate(
        issued = as.integer(!is.na(next_noa)),
        days_to_issue = dplyr::if_else(
            issued == 1L,
            pmax(as.numeric(next_noa - due_date), 0),
            as.numeric(pull_date - due_date)
        ),
        cohort_group = factor(
            dplyr::case_when(
                lubridate::year(due_date) >= 2026 ~ "2026",
                lubridate::year(due_date) >= 2025 ~ "2025",
                .default = "2013-2024"
            ),
            levels = COHORT_LEVELS
        ),
        exposure = factor(
            dplyr::if_else(fl_noidx_any, "Flagged", "Not flagged"),
            levels = EXPOSURE_LEVELS
        )
    )

## Fits ----
km_overall <- survival::survfit(
    survival::Surv(days_to_issue, issued) ~ cohort_group,
    data = at_risk,
    conf.type = "log-log"
)
km_by_flag <- survival::survfit(
    survival::Surv(days_to_issue, issued) ~ cohort_group + exposure,
    data = at_risk,
    conf.type = "log-log"
)

## Post-processing ----
match_strata <- function(x, field) {
    stringr::str_trim(
        stringr::str_match(x, sprintf("%s=(.+?)(?:,|$)", field))[, 2]
    )
}

split_strata <- function(dat) {
    out <- dat |>
        dplyr::mutate(
            cohort_group = factor(
                match_strata(strata, "cohort_group"),
                levels = COHORT_LEVELS
            ),
            exposure = factor(
                match_strata(strata, "exposure"),
                levels = EXPOSURE_LEVELS
            )
        ) |>
        dplyr::select(-strata)
    out
}

## Survival here is the proportion not yet issued
tidy_curve <- function(fit, fit_name) {
    broom::tidy(fit) |>
        dplyr::transmute(
            fit = fit_name,
            strata,
            time,
            n_risk = n.risk,
            n_event = n.event,
            n_censor = n.censor,
            issued_cuminc = 1 - estimate,
            issued_lower = 1 - conf.high,
            issued_upper = 1 - conf.low
        ) |>
        split_strata()
}

curves <- dplyr::bind_rows(
    tidy_curve(km_overall, "overall"),
    tidy_curve(km_by_flag, "by_flag")
)

tidy_milestones <- function(fit, fit_name) {
    fit_summary <- summary(fit, times = MILESTONES, extend = FALSE)
    tibble::tibble(
        fit = fit_name,
        strata = as.character(fit_summary$strata),
        time = fit_summary$time,
        n_risk = fit_summary$n.risk,
        issued_cuminc = 1 - fit_summary$surv,
        issued_lower = 1 - fit_summary$upper,
        issued_upper = 1 - fit_summary$lower
    ) |>
        split_strata()
}

final_rows <- curves |>
    dplyr::group_by(fit, cohort_group, exposure) |>
    dplyr::slice_max(time, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::select(
        fit,
        time,
        n_risk,
        issued_cuminc,
        issued_lower,
        issued_upper,
        cohort_group,
        exposure
    )

milestones <- dplyr::bind_rows(
    tidy_milestones(km_overall, "overall"),
    tidy_milestones(km_by_flag, "by_flag"),
    final_rows
)

count_strata <- function(dat, fit_name, ...) {
    dat |>
        dplyr::group_by(...) |>
        dplyr::summarize(
            fit = fit_name,
            n_at_risk = dplyr::n(),
            n_never_issued = sum(issued == 0L),
            n_off_schedule = sum(issued == 1L & !next_contig),
            max_follow_up = max(as.numeric(pull_date - due_date)),
            .groups = "drop"
        )
}

stratum_counts <- dplyr::bind_rows(
    count_strata(at_risk, "overall", cohort_group),
    count_strata(at_risk, "by_flag", cohort_group, exposure)
)

milestones <- milestones |>
    dplyr::left_join(stratum_counts, by = c("fit", "cohort_group", "exposure"))

## Save ----
saveRDS(
    list(
        overall = km_overall,
        by_flag = km_by_flag,
        pull_date = pull_date
    ),
    here::here("data", "model_objects", "sens_never_issued_km.rds"),
    compress = "xz"
)
arrow::write_parquet(
    curves,
    here::here("data", "sens_never_issued_km.parquet")
)
arrow::write_parquet(
    milestones,
    here::here("data", "sens_never_issued_km_milestones.parquet")
)
