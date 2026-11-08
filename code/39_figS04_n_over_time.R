## 39_figS04_n_over_time.R ----
##
## Input:  data/analytic_sample.parquet
## Output: plots/figS04_n_over_time.pdf
##         plots/figS04_n_over_time.jpg
##         output/figS04_data.csv

## Imports ----
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(arrow)
library(readr)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "mk_nytimes.R"))

## Constants ----
LEV <- c(
    'Grants with "disfavored" terms',
    'Grants without "disfavored" terms'
)

## Data ----
analytic_df <- arrow::read_parquet(
    here::here("data", "analytic_sample.parquet")
) |>
    dplyr::mutate(
        qdate = budget_quarter,
        grp = factor(
            dplyr::if_else(fl_noidx_any, LEV[1], LEV[2]),
            levels = LEV
        )
    )

size_df <- analytic_df |> dplyr::count(qdate, grp, name = "n")
fig_data <- tidyr::pivot_wider(
    size_df,
    names_from = grp,
    values_from = n,
    values_fill = 0
)

## Figure ----
p <- ggplot2::ggplot(size_df, ggplot2::aes(qdate, n, fill = grp)) +
    ggplot2::geom_col(
        width = 80,
        position = ggplot2::position_stack(reverse = TRUE)
    ) +
    ggplot2::scale_fill_manual(
        values = setNames(c(col_flagged, col_unflagged), LEV),
        name = NULL,
        guide = ggplot2::guide_legend(reverse = TRUE)
    ) +
    ggplot2::scale_x_date(
        date_breaks = "2 years",
        date_labels = "%Y",
        expand = ggplot2::expansion(mult = c(0.01, 0.01))
    ) +
    ggplot2::scale_y_continuous(
        labels = scales::comma,
        expand = ggplot2::expansion(mult = c(0, 0.05))
    ) +
    ggplot2::labs(x = NULL, y = "Continuations in analytic sample, n") +
    mk_nytimes() +
    border +
    efig_text +
    ggplot2::theme(
        legend.position = c(0.09, 0.99),
        legend.justification = c(0, 1),
        legend.background = legbox
    )

## Save ----
save_fig("figS04_n_over_time", p, w = 11, h = 5.2, scale = 0.9)
readr::write_csv(fig_data, here::here("output", "figS04_data.csv"))
