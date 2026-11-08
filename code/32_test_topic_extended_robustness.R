## 32_test_topic_extended_robustness.R ----
##
## Extended robustness sensitivities for the topic-gradient DiD (flagged
## off-topic and on-topic vs not flagged), mirroring the flagged-vocabulary
## extended robustness -- a lateness-threshold sweep and a due-date-anchored
## outcome.
##
## Input:  data/analytic_sample.parquet
##         data/analytic_base.parquet
##         data/topic_labels.parquet
## Output: data/model_objects/sens_topic_threshold.rds
##         data/model_objects/sens_topic_selection.rds
##         data/sens_topic_extended_robustness.parquet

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

## Options ----
fixest::setFixest_notes(FALSE)

## Data ----
lab <- arrow::read_parquet(here::here("data", "topic_labels.parquet")) |>
    dplyr::transmute(core = row_id, label)

base <- arrow::read_parquet(here::here("data", "analytic_sample.parquet")) |>
    dplyr::mutate(
        late30 = as.integer(gap > 30),
        yr = budget_year,
        qoy = as.character(lubridate::quarter(budget_quarter)),
        post = as.integer(budget_year >= 2025)
    )

tbase <- base |>
    dplyr::left_join(lab, by = "core") |>
    dplyr::mutate(
        grp = categorize_topic(fl_noidx_any, label),
        off01 = as.integer(grp == "off"),
        on01 = as.integer(grp == "on")
    ) |>
    dplyr::filter(!is.na(grp))

## Processing ----
fit_grad <- function(fe, dat, y = "late30") {
    fixest::feols(
        stats::as.formula(
            sprintf("%s ~ off01 + on01 + off01:post + on01:post | %s", y, fe)
        ),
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

GRAD_TERM <- c(`off01:post` = "off-topic", `on01:post` = "on-topic")

## Family: lateness threshold (30 primary, 45, 60, 90) ----
notice_dates <- arrow::read_parquet(
    here::here("data", "analytic_base.parquet")
)$next_notice_date
pull_date <- max(notice_dates, na.rm = TRUE)
thresholds <- c(30L, 45L, 60L, 90L)
thr_grad <- purrr::map(thresholds, function(t) {
    d <- tbase |>
        dplyr::filter(quarter_end + t <= pull_date) |>
        dplyr::mutate(lateN = as.integer(gap > t))
    slim_fixest(fit_grad("ic^yr + qoy + activity", d, y = "lateN"))
})
names(thr_grad) <- paste0("gt", thresholds)
thr_rows <- purrr::imap_dfr(
    thr_grad,
    function(f, s) extract_rows(f, "threshold", s, GRAD_TERM)
)

## Family: selection (due-date-anchored outcome) ----
tbase_due <- tbase |>
    dplyr::mutate(
        late_due = as.integer(as.numeric(next_notice_date - due_date) > 30)
    )
sel_grad <- list(
    primary = slim_fixest(fit_grad("ic^yr + qoy + activity", tbase)),
    due_date = slim_fixest(
        fit_grad("ic^yr + qoy + activity", tbase_due, y = "late_due")
    )
)
sel_rows <- purrr::imap_dfr(
    sel_grad,
    function(f, s) extract_rows(f, "selection", s, GRAD_TERM)
)

robustness <- dplyr::bind_rows(thr_rows, sel_rows)

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    list(topic = thr_grad, thresholds = thresholds),
    here::here("data", "model_objects", "sens_topic_threshold.rds"),
    compress = "xz"
)
saveRDS(
    list(topic = sel_grad),
    here::here("data", "model_objects", "sens_topic_selection.rds"),
    compress = "xz"
)
arrow::write_parquet(
    robustness,
    here::here("data", "sens_topic_extended_robustness.parquet")
)
