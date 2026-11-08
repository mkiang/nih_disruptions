## 46_figS12_never_issued.R ----
##
## Input:  data/sens_never_issued_km.parquet
##         data/sens_never_issued_km_milestones.parquet
## Output: plots/figS12_never_issued.pdf
##         plots/figS12_never_issued.jpg
##         output/figS12_never_issued_data.csv

## Imports ----
library(dplyr)
library(ggplot2)
library(arrow)
library(readr)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "mk_nytimes.R"))

## Constants ----
XMAX <- 730
XBREAKS <- c(0, 180, 365, 550, 730)
YBREAKS <- seq(0, 70, 10)
LABEL_LEFT <- 140
LABEL_TOP <- 67.5
LABEL_GAP <- 5.4
LABEL_PAD <- 2.7
LEV <- c(
    'Grants with "disfavored" terms',
    'Grants without "disfavored" terms'
)
## The 2026 cohort is dropped. Its follow-up is too short to distinguish a
## continuation never made from one not yet made.
FACETS <- c(
    "2013-2024" = "Due 2013-2024",
    "2025" = "Due 2025"
)

## Data ----
as_facet <- function(value) {
    factor(FACETS[as.character(value)], levels = FACETS)
}

curve_df <- arrow::read_parquet(
    here::here("data", "sens_never_issued_km.parquet")
) |>
    dplyr::filter(
        fit == "by_flag",
        time <= XMAX,
        cohort_group %in% names(FACETS)
    ) |>
    dplyr::transmute(
        cohort = as_facet(cohort_group),
        grp = factor(
            dplyr::if_else(exposure == "Flagged", LEV[1], LEV[2]),
            levels = LEV
        ),
        days = time,
        not_issued = 100 * (1 - issued_cuminc),
        not_issued_lower = 100 * (1 - issued_upper),
        not_issued_upper = 100 * (1 - issued_lower)
    )

never_df <- arrow::read_parquet(
    here::here("data", "sens_never_issued_km_milestones.parquet")
) |>
    dplyr::filter(
        fit == "by_flag",
        cohort_group %in% names(FACETS)
    ) |>
    dplyr::group_by(cohort_group, exposure) |>
    dplyr::slice_max(time, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::transmute(
        cohort = as_facet(cohort_group),
        exposure = as.character(exposure),
        txt = sprintf(
            "Kaplan-Meier: %.2f%% (%.2f to %.2f); observed: %s (%.2f%%)",
            100 * (1 - issued_cuminc),
            100 * (1 - issued_upper),
            100 * (1 - issued_lower),
            sprintf("n=%s", format_count(n_never_issued)),
            100 * n_never_issued / n_at_risk
        )
    )

label_df <- dplyr::bind_rows(
    dplyr::transmute(
        dplyr::distinct(never_df, cohort),
        cohort,
        txt = "Continuations that were never issued",
        y = LABEL_TOP,
        col = "grey25"
    ),
    dplyr::transmute(
        dplyr::filter(never_df, exposure == "Flagged"),
        cohort,
        txt,
        y = LABEL_TOP - LABEL_GAP,
        col = col_flagged
    ),
    dplyr::transmute(
        dplyr::filter(never_df, exposure == "Not flagged"),
        cohort,
        txt,
        y = LABEL_TOP - 2 * LABEL_GAP,
        col = col_unflagged
    )
) |>
    dplyr::mutate(days = LABEL_LEFT)

panel_df <- label_df |>
    dplyr::distinct(cohort) |>
    dplyr::mutate(
        xmin = LABEL_LEFT - 10,
        xmax = XMAX,
        ymin = LABEL_TOP - 2 * LABEL_GAP - LABEL_PAD,
        ymax = LABEL_TOP + LABEL_PAD
    )

## Figure ----
p <- ggplot2::ggplot(
    curve_df,
    ggplot2::aes(days, not_issued, color = grp, fill = grp)
) +
    ggplot2::geom_ribbon(
        ggplot2::aes(ymin = not_issued_lower, ymax = not_issued_upper),
        alpha = 0.2,
        color = NA
    ) +
    ggplot2::geom_step(linewidth = 0.9, alpha = 0.9) +
    ggplot2::geom_rect(
        data = panel_df,
        ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
        fill = "white",
        color = NA,
        inherit.aes = FALSE
    ) +
    ggplot2::geom_text(
        data = label_df,
        ggplot2::aes(days, y, label = txt),
        color = label_df$col,
        hjust = 0,
        size = 3.8,
        inherit.aes = FALSE
    ) +
    ggplot2::facet_wrap(~cohort, nrow = 1) +
    ggplot2::scale_color_manual(
        values = setNames(c(col_flagged, col_unflagged), LEV),
        name = NULL
    ) +
    ggplot2::scale_fill_manual(
        values = setNames(c(col_flagged, col_unflagged), LEV),
        name = NULL
    ) +
    ggplot2::scale_x_continuous(
        breaks = XBREAKS,
        expand = ggplot2::expansion(mult = c(0.02, 0.05))
    ) +
    ggplot2::scale_y_continuous(
        breaks = YBREAKS,
        expand = ggplot2::expansion(mult = c(0.02, 0.03))
    ) +
    ggplot2::coord_cartesian(ylim = c(0, 70)) +
    ggplot2::labs(
        x = "Days since continuation due date",
        y = "At-risk continuations not yet issued, %"
    ) +
    mk_nytimes() +
    border +
    efig_text +
    ggplot2::theme(
        legend.position = "bottom",
        panel.spacing.x = grid::unit(1.4, "lines"),
        plot.margin = grid::unit(c(0.35, 0.9, 0.3, 0.35), "cm")
    )

## Save ----
save_fig("figS12_never_issued", p, w = 11, h = 5.2, scale = 0.9)
readr::write_csv(
    curve_df,
    here::here("output", "figS12_never_issued_data.csv")
)
