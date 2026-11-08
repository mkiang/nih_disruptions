## 35_fig01_delayed_continuations.R ----
## 
## Input:  data/analytic_sample.parquet
## Output: plots/fig01_delayed_continuations.pdf
##         plots/fig01_delayed_continuations.jpg
##         output/fig01_delayed_cdf.csv
##         output/fig01_delayed_trend.csv

## Imports ----
library(dplyr)
library(lubridate)
library(purrr)
library(tidyr)
library(ggplot2)
library(ggblend)
library(patchwork)
library(arrow)
library(readr)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "mk_nytimes.R"))

## Constants ----
A_2026 <- "#57537D"
A_2025 <- "#B77538"
A_PRE <- "#0084AF"
A_OTHER <- "#555555"
FL_COL <- col_flagged
UN_COL <- col_unflagged
GAP_COL <- "#D4D4D4"
BREAKS <- c(-30, -14, -7, 0, 30, 60, 90, 120)
THR <- 30L
CUT <- as.Date("2024-11-16")
LEG <- c(
    flagged = 'Grants with "disfavored" terms',
    unflagged = 'Grants without "disfavored" terms',
    gap = "Difference, percentage points"
)

## Data ----
analytic_df <- arrow::read_parquet(
    here::here("data", "analytic_sample.parquet")
)

## Panel A ----
gap_pre_df <- analytic_df |>
    dplyr::filter(budget_year < 2025) |>
    dplyr::select(budget_year, gap)
gap_2025_df <- analytic_df |>
    dplyr::filter(budget_year == 2025) |>
    dplyr::select(budget_year, gap)
gap_2026_df <- analytic_df |>
    dplyr::filter(budget_year >= 2026) |>
    dplyr::select(budget_year, gap)

median_pre <- stats::median(gap_pre_df$gap)
median_df <- tibble::tibble(
    x = c(
        median_pre,
        stats::median(gap_2025_df$gap),
        stats::median(gap_2026_df$gap)
    ) + 0.5,
    y = 0.5,
    fill = c(A_PRE, A_2025, A_2026)
)
XBREAKS <- sort(c(-30, median_pre, 0, 30, 60, 90, 120))
ecdf_at_breaks <- function(df) {
    purrr::map_dbl(BREAKS, \(x) mean(df$gap <= x))
}
cdf_df <- tibble::tibble(
    gap = BREAKS,
    pre2025 = ecdf_at_breaks(gap_pre_df),
    yr2025 = ecdf_at_breaks(gap_2025_df),
    yr2026 = ecdf_at_breaks(gap_2026_df)
)

LEV_A <- c("2013-2024", "2013-2024 average", "2025", "2026 (through June)")
col_df <- dplyr::bind_rows(
    dplyr::transmute(gap_pre_df, gap, series = "2013-2024 average"),
    dplyr::transmute(gap_2025_df, gap, series = "2025"),
    dplyr::transmute(gap_2026_df, gap, series = "2026 (through June)")
)
panel_a_p <- ggplot2::ggplot() +
    ggplot2::geom_hline(
        yintercept = 0.5,
        linewidth = 0.3,
        color = "grey75",
        linetype = 2
    ) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.35, color = "grey60") +
    ggplot2::stat_ecdf(
        data = gap_pre_df,
        ggplot2::aes(gap, group = budget_year, color = "2013-2024"),
        linewidth = 0.5,
        alpha = 0.3,
        pad = FALSE
    ) +
    (ggplot2::stat_ecdf(
        data = col_df,
        ggplot2::aes(gap, color = series),
        linewidth = 1.2,
        alpha = 0.85,
        pad = FALSE
    ) |>
        ggblend::partition(ggplot2::vars(series)) |>
        ggblend::blend("multiply")) +
    ggplot2::geom_point(
        data = median_df,
        ggplot2::aes(x, y),
        shape = 21,
        fill = median_df$fill,
        color = "white",
        size = 3,
        alpha = 0.8,
        stroke = 0.9
    ) +
    ggplot2::scale_color_manual(
        values = c(
            "2013-2024" = A_OTHER,
            "2013-2024 average" = A_PRE,
            "2025" = A_2025,
            "2026 (through June)" = A_2026
        ),
        breaks = LEV_A,
        name = NULL,
        guide = ggplot2::guide_legend(
            override.aes = list(
                linewidth = c(0.5, 1.2, 1.2, 1.2),
                alpha = c(0.6, 1, 1, 1)
            )
        )
    ) +
    ggplot2::scale_x_continuous(
        breaks = XBREAKS,
        limits = c(-30, 120),
        expand = ggplot2::expansion(mult = c(0.005, 0.005))
    ) +
    ggplot2::scale_y_continuous(
        labels = scales::percent,
        limits = c(0, 1),
        expand = ggplot2::expansion(mult = c(0.005, 0.005))
    ) +
    ggplot2::labs(
        x = "Funding gap, days",
        y = "Cumulative grant continuations, %"
    ) +
    mk_nytimes() +
    border +
    ggplot2::theme(
        legend.position = c(0.98, 0.03),
        legend.justification = c(1, 0),
        legend.background = legbox
    )

## Panel B ----
trend_df <- analytic_df |>
    dplyr::mutate(
        late30 = as.integer(gap > THR),
        grp = dplyr::if_else(fl_noidx_any, "flagged", "unflagged")
    ) |>
    dplyr::group_by(budget_quarter, grp) |>
    dplyr::summarize(n = dplyr::n(), k = sum(late30), .groups = "drop")

ci_df <- purrr::map2(
    trend_df$k,
    trend_df$n,
    \(k, n) tibble::as_tibble_row(calculate_wilson(k, n))
) |>
    dplyr::bind_rows()
trend_df <- dplyr::bind_cols(trend_df, ci_df)

## Percentage and percentage points share a scale here, so the bars need no
## rescaling and no secondary axis.
gap_df <- trend_df |>
    dplyr::select(budget_quarter, grp, p) |>
    tidyr::pivot_wider(names_from = grp, values_from = p) |>
    dplyr::mutate(gap_pp = flagged - unflagged)

panel_b_p <- ggplot2::ggplot(
    trend_df,
    ggplot2::aes(budget_quarter, p, color = grp, fill = grp)
) +
    ggplot2::geom_col(
        data = gap_df,
        ggplot2::aes(budget_quarter, gap_pp, fill = "gap"),
        inherit.aes = FALSE,
        width = 80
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
        ggblend::partition(ggplot2::vars(grp)) |>
        ggblend::blend("multiply")) +
    ggplot2::scale_color_manual(
        values = c(flagged = FL_COL, unflagged = UN_COL),
        breaks = c("flagged", "unflagged"),
        labels = LEG[c("flagged", "unflagged")],
        name = NULL,
        guide = ggplot2::guide_legend(
            order = 1,
            override.aes = list(linewidth = 1.2)
        )
    ) +
    ggplot2::scale_fill_manual(
        values = c(flagged = FL_COL, unflagged = UN_COL, gap = GAP_COL),
        breaks = "gap",
        labels = LEG["gap"],
        name = NULL,
        guide = ggplot2::guide_legend(order = 2)
    ) +
    ggplot2::scale_x_date(
        date_breaks = "2 years",
        date_labels = "%Y",
        expand = ggplot2::expansion(mult = c(0.01, 0.01))
    ) +
    ggplot2::scale_y_continuous(
        labels = function(x) paste0(x, "%"),
        expand = ggplot2::expansion(mult = c(0.01, 0.03))
    ) +
    ggplot2::labs(
        x = NULL,
        y = "Continuations delayed >30 days per quarter, %"
    ) +
    mk_nytimes() +
    border +
    ggplot2::theme(
        legend.position = c(0.03, 0.97),
        legend.justification = c(0, 1),
        legend.background = ggplot2::element_blank(),
        legend.box.background = legbox,
        legend.box.margin = ggplot2::margin(2, 4, 2, 2),
        legend.spacing.y = grid::unit(0, "pt")
    )

## Save ----
save_fig("fig01_delayed_continuations", panel_a_p | panel_b_p, w = 11, h = 4.7)
readr::write_csv(cdf_df, here::here("output", "fig01_delayed_cdf.csv"))
readr::write_csv(
    dplyr::left_join(
        trend_df,
        dplyr::select(gap_df, budget_quarter, gap_pp),
        by = "budget_quarter"
    ),
    here::here("output", "fig01_delayed_trend.csv")
)
