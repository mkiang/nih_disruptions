## 15_test_extended_robustness.R ----
##
## Extended robustness sensitivities for the flagged-vocabulary DiD
##
## Input:  data/analytic_sample.parquet
##         data/analytic_base.parquet
##         data/cohort_flagged.parquet
## Output: data/model_objects/sens_threshold.rds
##         data/model_objects/sens_selection.rds
##         data/sens_bstart_shift.parquet
##         data/sens_coverage_holes.parquet
##         data/sens_extended_robustness.parquet

## Imports ----
library(dplyr)
library(lubridate)
library(fixest)
library(arrow)
library(purrr)
library(tibble)
library(fs)
library(here)
source(here::here("code", "utils.R"))

## Constants ----
FLAG_TERM <- c(`flag01:post` = "flagged")
MODEL_COLS <- c(
    "core",
    "ic",
    "activity",
    "flag01",
    "yr",
    "qoy",
    "post",
    "late30"
)

## Infrastructure ----
fs::dir_create(here::here("data", "model_objects"))

## Options ----
fixest::setFixest_notes(FALSE)

## Data ----
base <- arrow::read_parquet(here::here("data", "analytic_sample.parquet")) |>
    dplyr::mutate(
        late30 = as.integer(gap > 30),
        flag01 = as.integer(fl_noidx_any),
        yr = budget_year,
        qoy = as.character(lubridate::quarter(budget_quarter)),
        post = as.integer(budget_year >= 2025)
    )

## Processing ----
fit_flag <- function(fe, dat, y = "late30") {
    fixest::feols(
        stats::as.formula(sprintf("%s ~ flag01 + flag01:post | %s", y, fe)),
        data = dat,
        cluster = ~core
    )
}

extract_rows <- function(fit, family, spec, term_map) {
    co <- stats::coef(fit)
    ci <- stats::confint(fit)
    purrr::imap_dfr(term_map, function(grp, term) {
        present <- term %in% names(co)
        tibble::tibble(
            family = family,
            spec = spec,
            group = grp,
            pp = if (present) 100 * unname(co[term]) else NA_real_,
            lower = if (present) 100 * ci[term, 1] else NA_real_,
            upper = if (present) 100 * ci[term, 2] else NA_real_,
            n_obs = stats::nobs(fit)
        )
    })
}

## Lateness threshold (30 primary, 45, 60, 90) ----
notice_dates <- arrow::read_parquet(
    here::here("data", "analytic_base.parquet")
)$next_notice_date
pull_date <- max(notice_dates, na.rm = TRUE)
thresholds <- c(30L, 45L, 60L, 90L)
thr_flag <- purrr::map(thresholds, function(t) {
    d <- base |>
        dplyr::filter(quarter_end + t <= pull_date) |>
        dplyr::mutate(lateN = as.integer(gap > t))
    slim_fixest(fit_flag("ic^yr + qoy + activity", d, y = "lateN"))
})
names(thr_flag) <- paste0("gt", thresholds)
thr_base_tbl <- tibble::tibble(
    family = "threshold",
    spec = paste0("gt", thresholds),
    baseline = purrr::map_dbl(
        thresholds,
        function(t) {
            d <- dplyr::filter(base, quarter_end + t <= pull_date)
            mean(as.integer(d$gap > t))
        }
    )
)
thr_rows <- purrr::imap_dfr(
    thr_flag,
    function(f, s) extract_rows(f, "threshold", s, FLAG_TERM)
)

## Selection (non-contiguous recode, due-date outcome) ----
nc <- arrow::read_parquet(here::here("data", "cohort_flagged.parquet")) |>
    dplyr::filter(
        is_primary_mech(activity),
        has_text,
        next_type == "5",
        !is.na(next_bstart),
        !is.na(next_noa),
        as.numeric(next_bstart - due_date) > 60,
        lubridate::year(due_date) >= 2013,
        lubridate::year(due_date) <= 2026
    ) |>
    dplyr::transmute(
        core,
        ic,
        activity,
        flag01 = as.integer(fl_noidx_any),
        yr = lubridate::year(due_date),
        qoy = as.character(lubridate::quarter(due_date)),
        post = as.integer(lubridate::year(due_date) >= 2025),
        late30 = 1L,
        days_uncovered = as.numeric(next_bstart - due_date)
    )

## Coverage gaps by era ----
coverage_holes <- nc |>
    dplyr::mutate(era = dplyr::if_else(post == 1L, "2025-2026", "2013-2024")) |>
    dplyr::summarize(
        n_holes = dplyr::n(),
        n_flagged = sum(flag01),
        median_days = stats::median(days_uncovered),
        .by = era
    )

recoded <- dplyr::bind_rows(
    base |> dplyr::select(dplyr::all_of(MODEL_COLS)),
    nc |> dplyr::select(dplyr::all_of(MODEL_COLS))
)

base_due <- base |>
    dplyr::mutate(
        late_due = as.integer(as.numeric(next_notice_date - due_date) > 30)
    )

sel_flag <- list(
    primary = slim_fixest(fit_flag("ic^yr + qoy + activity", base)),
    recode = slim_fixest(fit_flag("ic^yr + qoy + activity", recoded)),
    due_date = slim_fixest(
        fit_flag("ic^yr + qoy + activity", base_due, y = "late_due")
    )
)
sel_rows <- purrr::imap_dfr(
    sel_flag,
    function(f, s) extract_rows(f, "selection", s, FLAG_TERM)
)

## Flagged/unflagged segment counts per estimation sample ----
count_split <- function(dat) {
    c(treated = sum(dat$flag01 == 1L), control = sum(dat$flag01 == 0L))
}
thr_split <- purrr::map(
    thresholds,
    function(t) count_split(dplyr::filter(base, quarter_end + t <= pull_date))
)
counts_tbl <- dplyr::bind_rows(
    tibble::tibble(
        family = "threshold",
        spec = paste0("gt", thresholds),
        treated = purrr::map_dbl(thr_split, function(x) x[["treated"]]),
        control = purrr::map_dbl(thr_split, function(x) x[["control"]])
    ),
    tibble::tibble(
        family = "selection",
        spec = c("primary", "recode", "due_date"),
        treated = c(
            count_split(base)[["treated"]],
            count_split(recoded)[["treated"]],
            count_split(base_due)[["treated"]]
        ),
        control = c(
            count_split(base)[["control"]],
            count_split(recoded)[["control"]],
            count_split(base_due)[["control"]]
        )
    )
)

robustness <- dplyr::bind_rows(thr_rows, sel_rows) |>
    dplyr::left_join(thr_base_tbl, by = c("family", "spec")) |>
    dplyr::left_join(counts_tbl, by = c("family", "spec"))

## Coverage of the continuation budget period by era ----
bstart_shift <- base |>
    dplyr::mutate(
        sched = as.numeric(next_budget_start - due_date),
        era = dplyr::if_else(post == 1L, "2025-2026", "2013-2024")
    ) |>
    dplyr::group_by(era) |>
    dplyr::summarize(
        n = dplyr::n(),
        coverage_hole_share = mean(sched > 0, na.rm = TRUE),
        mean = mean(sched, na.rm = TRUE),
        median = stats::median(sched, na.rm = TRUE),
        q25 = stats::quantile(sched, 0.25, na.rm = TRUE),
        q75 = stats::quantile(sched, 0.75, na.rm = TRUE),
        .groups = "drop"
    )

## Save ----
saveRDS(
    list(flagged = thr_flag, thresholds = thresholds),
    here::here("data", "model_objects", "sens_threshold.rds"),
    compress = "xz"
)
saveRDS(
    list(flagged = sel_flag, n_recoded = nrow(nc)),
    here::here("data", "model_objects", "sens_selection.rds"),
    compress = "xz"
)
arrow::write_parquet(
    robustness,
    here::here("data", "sens_extended_robustness.parquet")
)
arrow::write_parquet(
    bstart_shift,
    here::here("data", "sens_bstart_shift.parquet")
)
arrow::write_parquet(
    coverage_holes,
    here::here("data", "sens_coverage_holes.parquet")
)
