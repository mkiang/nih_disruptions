## 38_figS03_event_studies.R ----
##
## Input:  data/model_objects/sens_pretrends.rds
##         data/model_objects/sens_topic_pretrends.rds
##         data/model_objects/did_forest_q.rds
##         data/model_objects/topic_did_forest_q.rds
## Output: plots/figS03_event_studies.pdf
##         plots/figS03_event_studies.jpg
##         output/figS03_event_studies.csv

## Imports ----
library(dplyr)
library(lubridate)
library(ggplot2)
library(readr)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "mk_nytimes.R"))

## Constants ----
LEV <- c("flagged", "off", "on")
COLS <- c(flagged = col_flagged, off = col_offtopic, on = col_ontopic)
CUT <- as.Date("2024-11-16")
Z <- stats::qnorm(0.975)

## Shutdown band ----
## Dropped from the figure (coauthor review) so the caption has no annotation
## left to explain. A difference-in-differences already removes a shock common
## to both groups, so the band was descriptive only. Kept for reuse.
## shutdowns_df <- tibble::tibble(
##     start = as.Date("2025-10-01"),
##     end = as.Date("2025-11-12")
## )

## Event-study coefficients ----
es_to_tbl <- function(coeftable) {
    tibble::tibble(
        rn = rownames(coeftable),
        est = 100 * coeftable[, "Estimate"],
        lower = 100 * (coeftable[, "Estimate"] - Z * coeftable[, "Std. Error"]),
        upper = 100 * (coeftable[, "Estimate"] + Z * coeftable[, "Std. Error"])
    )
}

es_flagged <- readRDS(
    here::here("data", "model_objects", "sens_pretrends.rds")
)$s09$es$coeftable |>
    es_to_tbl() |>
    dplyr::mutate(
        series = "flagged",
        yq = sub("^yq::", "", sub(":fl_noidx_any$", "", rn))
    ) |>
    dplyr::select(-rn) |>
    tibble::add_row(
        series = "flagged",
        yq = "2024Q4",
        est = 0,
        lower = 0,
        upper = 0
    )

es_topic <- readRDS(
    here::here("data", "model_objects", "sens_topic_pretrends.rds")
)$s09$gradient$es$coeftable |>
    es_to_tbl() |>
    dplyr::mutate(
        series = dplyr::if_else(grepl(":off01$", rn), "off", "on"),
        yq = sub("^yq::", "", sub(":(off01|on01)$", "", rn))
    ) |>
    dplyr::select(-rn) |>
    tibble::add_row(
        series = "off",
        yq = "2024Q4",
        est = 0,
        lower = 0,
        upper = 0
    ) |>
    tibble::add_row(series = "on", yq = "2024Q4", est = 0, lower = 0, upper = 0)

esq <- dplyr::bind_rows(es_flagged, es_topic) |>
    dplyr::mutate(
        yr = as.integer(substr(yq, 1, 4)),
        qtr = as.integer(substr(yq, 6, 6)),
        qdate = lubridate::make_date(yr, (qtr - 1) * 3 + 1, 1),
        series = factor(series, levels = LEV)
    ) |>
    dplyr::arrange(series, qdate)

## Per-facet adjusted DiD annotation ----
dd_flag <- readRDS(
    here::here("data", "model_objects", "did_forest_q.rds")
)$s09$coeftable
dd_topic <- readRDS(
    here::here("data", "model_objects", "topic_did_forest_q.rds")
)$s09$coeftable
did_lab <- function(coeftable, term) {
    e <- 100 * coeftable[term, "Estimate"]
    lo <- e - 100 * Z * coeftable[term, "Std. Error"]
    hi <- e + 100 * Z * coeftable[term, "Std. Error"]
    sprintf("Adjusted DiD: %+.1f (95%% CI, %.1f-%.1f)", e, lo, hi)
}
ann <- tibble::tibble(
    series = factor(LEV, levels = LEV),
    lab = c(
        did_lab(dd_flag, "flag01:post"),
        did_lab(dd_topic, "off01:post"),
        did_lab(dd_topic, "on01:post")
    )
)

FLAB <- ggplot2::as_labeller(c(
    flagged = "All flagged grants",
    off = "Flagged, not-on-topic grants",
    on = "Flagged, on-topic grants"
))
XLIM <- c(min(esq$qdate), max(esq$qdate))
LABY <- max(esq$upper)

## Figure ----
p <- ggplot2::ggplot(esq, ggplot2::aes(qdate, est, color = series)) +
    ## ggplot2::geom_rect(
    ##     data = shutdowns_df,
    ##     ggplot2::aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    ##     inherit.aes = FALSE,
    ##     fill = "grey72",
    ##     alpha = 0.55
    ## ) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.3, color = "grey60") +
    ggplot2::geom_vline(
        xintercept = CUT,
        linetype = 2,
        linewidth = 0.35,
        color = "grey70"
    ) +
    ggplot2::geom_errorbar(
        ggplot2::aes(ymin = lower, ymax = upper),
        width = 26,
        linewidth = 0.45
    ) +
    ggplot2::geom_point(
        ggplot2::aes(fill = series),
        shape = 21,
        color = "white",
        size = 1.9,
        stroke = 0.5
    ) +
    ggplot2::geom_label(
        data = ann,
        ggplot2::aes(x = XLIM[1], y = LABY, label = lab),
        inherit.aes = FALSE,
        hjust = 0,
        vjust = 1,
        size = 4,
        color = "grey20",
        fill = "white",
        alpha = 0.85,
        label.size = 0,
        label.padding = grid::unit(0.2, "lines")
    ) +
    ggplot2::facet_wrap(~series, ncol = 1, labeller = FLAB) +
    ggplot2::scale_color_manual(values = COLS, guide = "none") +
    ggplot2::scale_fill_manual(values = COLS, guide = "none") +
    ggplot2::scale_x_date(
        date_breaks = "3 years",
        date_labels = "%Y",
        limits = XLIM,
        expand = ggplot2::expansion(mult = c(0.02, 0.02))
    ) +
    ggplot2::scale_y_continuous(
        labels = function(x) sprintf("%+d", as.integer(x)),
        expand = ggplot2::expansion(mult = c(0.05, 0.08))
    ) +
    ggplot2::labs(
        x = NULL,
        y = "Excess delayed continuations vs not flagged, percentage points"
    ) +
    mk_nytimes() +
    border +
    efig_text

## Save ----
save_fig("figS03_event_studies", p, w = 9, h = 9.5)
readr::write_csv(esq, here::here("output", "figS03_event_studies.csv"))
