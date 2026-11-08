## 45_figS11_ic_contrast.R ----
##
## Input:  data/ic_late_rates.parquet
## Output: plots/figS11_ic_contrast.pdf
##         plots/figS11_ic_contrast.jpg
##         output/figS11_ic_contrast_data.csv

## Imports ----
library(dplyr)
library(ggplot2)
library(tibble)
library(arrow)
library(readr)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "mk_nytimes.R"))

## Constants ----
POST_ERA <- "2025-2026"
MIN_CELL <- 20
XBREAKS <- c(0, 20, 40, 60, 80)
LEV <- c(
    'Grants with "disfavored" terms',
    'Grants without "disfavored" terms'
)

## Data ----
rates_df <- arrow::read_parquet(here::here("data", "ic_late_rates.parquet")) |>
    dplyr::filter(era == POST_ERA)

contrast_df <- rates_df |>
    dplyr::filter(group %in% c("flagged", "not_flagged")) |>
    dplyr::group_by(ic) |>
    dplyr::filter(all(n >= MIN_CELL)) |>
    dplyr::ungroup()

## Institutes read top to bottom by their overall post-period late rate.
ic_order <- rates_df |>
    dplyr::filter(group == "all", ic %in% unique(contrast_df$ic)) |>
    dplyr::arrange(late_share) |>
    dplyr::pull(ic)

band_df <- tibble::tibble(
    ymin = seq(1, length(ic_order), by = 2) - 0.5,
    ymax = seq(1, length(ic_order), by = 2) + 0.5
)

plot_df <- contrast_df |>
    dplyr::mutate(
        ic = factor(ic, levels = ic_order),
        grp = factor(
            dplyr::if_else(group == "flagged", LEV[1], LEV[2]),
            levels = LEV
        )
    )

## Figure ----
p <- ggplot2::ggplot(plot_df, ggplot2::aes(late_share, ic, color = grp)) +
    ggplot2::geom_rect(
        data = band_df,
        ggplot2::aes(ymin = ymin, ymax = ymax, xmin = -Inf, xmax = Inf),
        inherit.aes = FALSE,
        fill = "grey93",
        color = NA
    ) +
    ggplot2::geom_vline(
        xintercept = XBREAKS,
        color = "grey80",
        linewidth = 0.3
    ) +
    ggplot2::geom_pointrange(
        ggplot2::aes(xmin = late_lower, xmax = late_upper),
        position = ggplot2::position_dodge(width = 0.65),
        shape = 16,
        size = 0.35,
        linewidth = 0.6
    ) +
    ggplot2::scale_color_manual(
        values = setNames(c(col_flagged, col_unflagged), LEV),
        name = NULL
    ) +
    ggplot2::scale_x_continuous(
        breaks = XBREAKS,
        limits = c(0, 80),
        expand = ggplot2::expansion(mult = c(0, 0))
    ) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = 0.5)) +
    ggplot2::labs(
        x = "Delayed continuations, January 2025 to June 2026, %",
        y = NULL
    ) +
    mk_nytimes() +
    border +
    efig_text +
    ggplot2::theme(
        legend.position = "bottom",
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank()
    )

## Save ----
save_fig("figS11_ic_contrast", p, w = 9, h = 7.5)
readr::write_csv(
    plot_df,
    here::here("output", "figS11_ic_contrast_data.csv")
)
