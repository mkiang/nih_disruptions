## 44_figS10_permutation.R ----
##
## Randomization-inference falsification figure. Histogram of the 10,000
## permutation-null difference-in-differences estimates (flag permuted within
## institute at the grant level), with the observed estimate marked. The null
## is centered near zero; the observed effect lies far in the tail.
##
## Input:  data/model_objects/sens_permutation.rds
## Output: output/figS10_permutation.csv
##         plots/figS10_permutation.pdf
##         plots/figS10_permutation.jpg

## Imports ----
library(dplyr)
library(ggplot2)
library(readr)
library(fs)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "mk_nytimes.R"))

## Data ----
perm <- readRDS(here::here("data", "model_objects", "sens_permutation.rds"))
null_df <- tibble::tibble(estimate = perm$null)
observed <- perm$observed
p_label <- if (perm$p_value < 1 / perm$n_perm + 1e-9) {
    sprintf("P < %s", format(1 / perm$n_perm, scientific = FALSE))
} else {
    sprintf("P = %.4f", perm$p_value)
}

## Save/Export ----
fs::dir_create(here::here("output"))
readr::write_csv(null_df, here::here("output", "figS10_permutation.csv"))

## Figure ----
p <- ggplot2::ggplot(null_df, ggplot2::aes(estimate)) +
    ggplot2::geom_density(
        fill = "grey75",
        color = "grey45",
        linewidth = 0.4,
        alpha = 0.5
    ) +
    ggplot2::geom_vline(
        xintercept = observed,
        color = col_flagged,
        linewidth = 1
    ) +
    ggplot2::annotate(
        "text",
        x = observed - 0.4,
        y = Inf,
        label = sprintf("Observed = %.1f pp\n(%s)", observed, p_label),
        hjust = 1,
        vjust = 1.6,
        color = col_flagged,
        size = 5,
        lineheight = 0.95
    ) +
    ggplot2::scale_x_continuous(
        breaks = scales::breaks_width(5),
        expand = ggplot2::expansion(mult = c(0.01, 0.02))
    ) +
    ggplot2::scale_y_continuous(
        expand = ggplot2::expansion(mult = c(0, 0.03))
    ) +
    ggplot2::labs(
        x = paste0(
            "Difference-in-differences estimate under permuted exposure\n",
            "(percentage point change in delayed continuations)"
        ),
        y = "Density (10,000 permutations)"
    ) +
    mk_nytimes() +
    border +
    efig_text +
    ggplot2::theme(
        panel.grid.major.x = ggplot2::element_line(
            color = "grey85",
            linewidth = 0.3
        ),
        panel.grid.minor = ggplot2::element_blank()
    )
save_fig("figS10_permutation", p, w = 9, h = 5)
