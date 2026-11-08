## 40_figS05_threshold_delay.R ----
##
## Input:  data/analytic_sample.parquet
## Output: plots/figS05_threshold_delay.pdf
##         plots/figS05_threshold_delay.jpg
##         output/figS05_threshold_delay.csv

## Imports ----
library(dplyr)
library(purrr)
library(tibble)
library(ggplot2)
library(ggblend)
library(arrow)
library(readr)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "mk_nytimes.R"))

## Constants ----
LEV <- c(">30 days", ">60 days", ">90 days")
COLS <- setNames(
    c(
        colorspace::darken(jama[3], 0.4),
        jama[3],
        colorspace::lighten(jama[3], 0.45)
    ),
    LEV
)
THRESHOLDS <- c(30L, 60L, 90L)
CUT <- as.Date("2024-11-16")

## Data ----
analytic_df <- arrow::read_parquet(
    here::here("data", "analytic_sample.parquet")
)

rate_at <- function(threshold) {
    analytic_df |>
        dplyr::mutate(late = as.integer(gap > threshold)) |>
        dplyr::group_by(budget_quarter) |>
        dplyr::summarize(n = dplyr::n(), k = sum(late), .groups = "drop") |>
        dplyr::mutate(threshold = sprintf(">%d days", threshold))
}
rates <- purrr::map_dfr(THRESHOLDS, rate_at)
ci <- purrr::map2(
    rates$k,
    rates$n,
    \(k, n) tibble::as_tibble_row(calculate_wilson(k, n))
) |>
    dplyr::bind_rows()
rates <- dplyr::bind_cols(rates, ci) |>
    dplyr::mutate(threshold = factor(threshold, levels = LEV))

## Figure ----
p <- ggplot2::ggplot(
    rates,
    ggplot2::aes(budget_quarter, p, color = threshold, fill = threshold)
) +
    ggplot2::geom_vline(
        xintercept = CUT,
        linetype = 2,
        linewidth = 0.35,
        color = "grey70"
    ) +
    ggplot2::geom_ribbon(
        ggplot2::aes(ymin = lower, ymax = upper),
        alpha = 0.3,
        color = NA
    ) +
    (ggplot2::geom_line(linewidth = 1.0, alpha = 0.9) |>
        ggblend::partition(ggplot2::vars(threshold)) |>
        ggblend::blend("multiply")) +
    ggplot2::scale_color_manual(
        values = COLS,
        name = NULL,
        guide = ggplot2::guide_legend(override.aes = list(linewidth = 1.2))
    ) +
    ggplot2::scale_fill_manual(values = COLS, guide = "none") +
    ggplot2::scale_x_date(
        date_breaks = "2 years",
        date_labels = "%Y",
        expand = ggplot2::expansion(mult = c(0.01, 0.01))
    ) +
    ggplot2::scale_y_continuous(
        labels = function(x) paste0(x, "%"),
        expand = ggplot2::expansion(mult = c(0.01, 0.05))
    ) +
    ggplot2::labs(x = NULL, y = "Continuations issued late per quarter, %") +
    mk_nytimes() +
    border +
    efig_text +
    ggplot2::theme(
        legend.position = c(0.03, 0.97),
        legend.justification = c(0, 1),
        legend.background = legbox
    )

## Save ----
save_fig("figS05_threshold_delay", p, w = 11, h = 5.2, scale = 0.9)
readr::write_csv(rates, here::here("output", "figS05_threshold_delay.csv"))
