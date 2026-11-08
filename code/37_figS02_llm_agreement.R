## 37_figS02_llm_agreement.R ----
##
## Input:  data/reliability_inter_model_pairwise.parquet
##         data/reliability_test_retest.parquet
## Output: plots/figS02_llm_agreement.pdf
##         plots/figS02_llm_agreement.jpg
##         output/figS02_llm_agreement.csv

## Imports ----
library(dplyr)
library(ggplot2)
library(arrow)
library(readr)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "mk_nytimes.R"))

## Constants ----
LAB <- c(
    claude_opus = "Claude\nOpus 4.8",
    claude_sonnet = "Claude\nSonnet 5",
    claude_haiku = "Claude\nHaiku 4.5",
    codex_gpt55 = "GPT-5.5",
    codex_gpt54 = "GPT-5.4",
    codex_gpt54mini = "GPT-\n5.4-mini"
)

## Data ----
pairwise_df <- arrow::read_parquet(
    here::here("data", "reliability_inter_model_pairwise.parquet")
) |>
    dplyr::filter(scale == "ordinal")
test_retest_df <- arrow::read_parquet(
    here::here("data", "reliability_test_retest.parquet")
) |>
    dplyr::filter(scale == "ordinal") |>
    dplyr::select(model, wkappa)

cells <- dplyr::bind_rows(
    dplyr::transmute(
        pairwise_df,
        row = model_a,
        col = model_b,
        wkappa,
        diag = FALSE
    ),
    dplyr::transmute(
        pairwise_df,
        row = model_b,
        col = model_a,
        wkappa,
        diag = FALSE
    ),
    dplyr::transmute(
        test_retest_df,
        row = model,
        col = model,
        wkappa,
        diag = TRUE
    )
) |>
    dplyr::mutate(
        row = factor(LAB[row], levels = rev(unname(LAB))),
        col = factor(LAB[col], levels = unname(LAB)),
        txt = dplyr::if_else(wkappa >= 0.85, "white", "grey15")
    )

readr::write_csv(
    dplyr::arrange(cells, col, row),
    here::here("output", "figS02_llm_agreement.csv")
)

ord <- setNames(seq_along(LAB), unname(LAB))
tri <- dplyr::filter(cells, ord[as.character(col)] <= ord[as.character(row)])

kmin <- floor(min(tri$wkappa) / 0.05) * 0.05
kmax <- ceiling(max(tri$wkappa) / 0.05) * 0.05
STEPS <- seq(kmin, kmax, 0.05)

## Figure ----
p <- ggplot2::ggplot(tri, ggplot2::aes(col, row, fill = wkappa)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.6) +
    ggplot2::geom_tile(
        data = dplyr::filter(tri, diag),
        fill = NA,
        color = "grey25",
        linewidth = 0.9
    ) +
    ggplot2::geom_text(
        ggplot2::aes(label = sprintf("%.2f", wkappa), color = txt),
        size = 3.6
    ) +
    ggplot2::scale_color_identity() +
    ggplot2::scale_fill_viridis_c(
        option = "mako",
        direction = -1,
        breaks = STEPS,
        limits = c(kmin, kmax),
        name = "Weighted κ",
        guide = ggplot2::guide_colourbar(
            direction = "vertical",
            title.position = "top",
            barwidth = grid::unit(0.9, "lines"),
            barheight = grid::unit(12, "lines")
        )
    ) +
    ggplot2::scale_x_discrete(expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = c(0, 0)) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = NULL, y = NULL) +
    mk_nytimes() +
    efig_text +
    ggplot2::theme(
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5),
        legend.position = c(1.05, 0.7),
        legend.justification = c(1, 0.5),
        legend.title = ggplot2::element_text(margin = ggplot2::margin(b = 12)),
        plot.margin = ggplot2::margin(6, 2, 6, 2)
    )

## Save ----
save_fig("figS02_llm_agreement", p, w = 6.2, h = 5.5)
