## 42_figS07_sensitivity_forest.R ----
##
## Input:  data/model_objects/sens_anchor.rds
##         data/model_objects/sens_exposure.rds
##         data/model_objects/sens_clustering.rds
##         data/sens_extended_robustness.parquet
## Output: output/figS07_sensitivity_forest.csv
##         plots/figS07_sensitivity_forest.pdf
##         plots/figS07_sensitivity_forest.jpg

## Imports ----
library(dplyr)
library(ggplot2)
library(ggforce)
library(ggtext)
library(arrow)
library(readr)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "mk_nytimes.R"))

## Constants ----
Z <- stats::qnorm(0.975)

COL_PRIMARY <- "black"
COL_COMPARE <- "#0072B2"

FAM <- c(
    exposure = "Exposure definition",
    threshold = "Outcome definition",
    selection = "At-risk selection",
    anchor = "Exposure anchor",
    variance = "Cluster-level (robust standard errors)"
)

SPECS <- tibble::tribble(
    ~family, ~key, ~label, ~primary,
    "anchor", "recent", "Most recent pre-2025 segment", TRUE,
    "anchor", "first", "First observed segment", FALSE,
    "exposure", "primary", "Investigator text only", TRUE,
    "exposure", "title", "Title only", FALSE,
    "exposure", "idxonly", "NIH index terms only", FALSE,
    "exposure", "full", "All text", FALSE,
    "exposure", "hiprec", "High precision terms only", FALSE,
    "exposure", "dei", "DEI terms only", FALSE,
    "variance", "core (primary)", "Grant", TRUE,
    "variance", "IC", "NIH Institute/Center", FALSE,
    "variance", "program officer", "Program officer", FALSE,
    "variance", "heteroskedastic (HC1)", "Unclustered", FALSE
)

## Extract flag x post from the cached fits ----
anchor_fits <- readRDS(
    here::here("data", "model_objects", "sens_anchor.rds")
)
exposure_fits <- readRDS(
    here::here("data", "model_objects", "sens_exposure.rds")
)
clustering_fits <- readRDS(
    here::here("data", "model_objects", "sens_clustering.rds")
)

grab_term <- function(m, term) {
    coefs <- m$coeftable[term, c("Estimate", "Std. Error")]
    c(est = 100 * coefs[["Estimate"]], se = 100 * coefs[["Std. Error"]])
}

pull_one <- function(family, key) {
    switch(family,
        anchor = grab_term(anchor_fits[[key]]$pooled, "fA:post"),
        exposure = grab_term(exposure_fits[[key]], "fX:post"),
        variance = grab_term(clustering_fits[[key]], "flag01:post")
    )
}

forest <- SPECS |> dplyr::mutate(est = NA_real_, se = NA_real_)
for (i in seq_len(nrow(forest))) {
    term_vals <- pull_one(forest$family[i], forest$key[i])
    forest$est[i] <- term_vals[["est"]]
    forest$se[i] <- term_vals[["se"]]
}
forest <- forest |>
    dplyr::mutate(lower = est - Z * se, upper = est + Z * se)

primary_est <- forest$est[forest$key == "primary"]

## Additional robustness families from the extended review ----
ext_labels <- tibble::tribble(
    ~family, ~key, ~label, ~primary,
    "threshold", "gt30", ">30 days", TRUE,
    "threshold", "gt45", ">45 days", FALSE,
    "threshold", "gt60", ">60 days", FALSE,
    "threshold", "gt90", ">90 days", FALSE,
    "selection", "primary", "Issued contiguous continuations", TRUE,
    "selection", "recode", "Non-contiguous recoded as late", FALSE,
    "selection", "due_date", "Delay from previous budget period end", FALSE
)
ext_vals <- arrow::read_parquet(
    here::here("data", "sens_extended_robustness.parquet")
) |>
    dplyr::filter(group == "flagged") |>
    dplyr::transmute(family, key = spec, est = pp, lower, upper, baseline)
ext <- ext_labels |>
    dplyr::left_join(ext_vals, by = c("family", "key")) |>
    dplyr::mutate(
        label = dplyr::case_when(
            family == "threshold" & key == "gt30" ~
                sprintf("%s (baseline rate: %.1f%%)", label, 100 * baseline),
            family == "threshold" ~
                sprintf("%s (%.1f%%)", label, 100 * baseline),
            TRUE ~ label
        ),
        label = dplyr::if_else(
            stringr::str_starts(label, ">"),
            paste0(intToUtf8(92L), label),
            label
        ),
        se = NA_real_
    ) |>
    dplyr::select(family, key, label, primary, est, se, lower, upper)
forest <- dplyr::bind_rows(forest, ext)

## Save/Export ----
fs::dir_create(here::here("output"))
readr::write_csv(
    dplyr::select(forest, family, key, label, primary, est, lower, upper),
    here::here("output", "figS07_sensitivity_forest.csv")
)

## Figure ----
plot_df <- forest |>
    dplyr::mutate(
        fam = factor(FAM[family], levels = unname(FAM)),
        disp = dplyr::if_else(primary, paste0("**", label, "**"), label),
        disp = factor(disp, levels = rev(disp))
    )

p <- ggplot2::ggplot(plot_df, ggplot2::aes(est, disp)) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.7, color = "grey20") +
    ggplot2::geom_vline(
        xintercept = primary_est,
        linetype = "dashed",
        linewidth = 0.5,
        color = "grey55"
    ) +
    ggplot2::geom_pointrange(
        data = dplyr::filter(plot_df, !primary),
        ggplot2::aes(xmin = lower, xmax = upper),
        shape = 16,
        size = 0.4,
        linewidth = 0.6,
        color = COL_COMPARE
    ) +
    ggplot2::geom_pointrange(
        data = dplyr::filter(plot_df, primary),
        ggplot2::aes(xmin = lower, xmax = upper),
        shape = 18,
        size = 0.75,
        linewidth = 0.6,
        color = COL_PRIMARY
    ) +
    ggforce::facet_col(
        ggplot2::vars(fam),
        scales = "free_y",
        space = "free"
    ) +
    ggplot2::scale_x_continuous(
        expand = ggplot2::expansion(mult = c(0.02, 0.05))
    ) +
    ggplot2::labs(
        x = paste0(
            "Adjusted difference-in-differences estimate\n",
            "(percentage point change in delayed continuations)"
        ),
        y = NULL
    ) +
    mk_nytimes() +
    border +
    efig_text +
    ggplot2::theme(
        axis.text.y = ggtext::element_markdown(size = 14),
        panel.grid.major.x = ggplot2::element_line(
            color = "grey85",
            linewidth = 0.3
        ),
        panel.grid.major.y = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank()
    )
save_fig("figS07_sensitivity_forest", p, w = 9, h = 9)
