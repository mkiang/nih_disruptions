## 43_figS09_topic_sensitivity_forest.R ----
##
## Input:  data/model_objects/topic_did_forest_q.rds
##         data/model_objects/sens_topic_anchor.rds
##         data/model_objects/sens_topic_exposure.rds
##         data/model_objects/sens_topic_clustering.rds
##         data/model_objects/sens_topic_contrasts.rds
##         data/sens_topic_extended_robustness.parquet
## Output: output/figS09_topic_sensitivity_forest.csv
##         plots/figS09_topic_sensitivity_forest.pdf
##         plots/figS09_topic_sensitivity_forest.jpg

## Imports ----
library(dplyr)
library(purrr)
library(arrow)
library(ggplot2)
library(ggforce)
library(ggtext)
library(readr)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "mk_nytimes.R"))

## Constants ----
Z <- stats::qnorm(0.975)

GLAB <- c(off = "Flagged, not-on-topic", on = "Flagged, on-topic")
GCOL <- setNames(c(col_offtopic, col_ontopic), unname(GLAB))

FAM <- c(
    contrast = "Topic contrast (borderline routing)",
    anchor = "Exposure anchor",
    exposure = "Exposure definition",
    threshold = "Outcome definition",
    selection = "At-risk selection",
    variance = "Variance estimator"
)

SPECS <- tibble::tribble(
    ~family, ~key, ~label, ~primary,
    "contrast", "primary", "Borderline as not-on-topic", TRUE,
    "contrast", "dropbl", "Borderline dropped", FALSE,
    "contrast", "bl2on", "Borderline as on-topic", FALSE,
    "contrast", "ord", "Borderline as own group (4-level)", FALSE,
    "contrast", "onvunfl", "Not-on-topic grants excluded", FALSE,
    "contrast", "cleanref", "Never-screened reference", FALSE,
    "anchor", "recent", "Most recent pre-2025 segment", TRUE,
    "anchor", "first", "First observed segment", FALSE,
    "exposure", "primary", "Investigator text only", TRUE,
    "exposure", "title", "Title only", FALSE,
    "exposure", "idxonly", "NIH index terms only", FALSE,
    "exposure", "full", "All text", FALSE,
    "exposure", "hiprec", "High precision terms only", FALSE,
    "exposure", "dei", "DEI terms only", FALSE,
    "variance", "core (primary)", "Grant cluster", TRUE,
    "variance", "IC", "NIH Institute/Center", FALSE,
    "variance", "program officer", "Program officer", FALSE,
    "variance", "heteroskedastic (HC1)", "Heteroskedastic (HC1)", FALSE
)

## Extract both DiD contrasts from the cached fits ----
prim_mod <- readRDS(
    here::here("data", "model_objects", "topic_did_forest_q.rds")
)[["s09"]]
contrast_fits <- readRDS(
    here::here("data", "model_objects", "sens_topic_contrasts.rds")
)
anchor_fits <- readRDS(
    here::here("data", "model_objects", "sens_topic_anchor.rds")
)
exposure_fits <- readRDS(
    here::here("data", "model_objects", "sens_topic_exposure.rds")
)
clustering_fits <- readRDS(
    here::here("data", "model_objects", "sens_topic_clustering.rds")
)

grab_term <- function(m, term) {
    if (!term %in% rownames(m$coeftable)) {
        return(c(est = NA_real_, se = NA_real_))
    }
    coefs <- m$coeftable[term, c("Estimate", "Std. Error")]
    c(est = 100 * coefs[["Estimate"]], se = 100 * coefs[["Std. Error"]])
}

pull_model <- function(family, key) {
    switch(family,
        contrast = if (key == "primary") prim_mod else contrast_fits[[key]],
        anchor = anchor_fits[[key]]$gradient$pooled,
        exposure = exposure_fits[[key]]$gradient,
        variance = clustering_fits[[key]]$gradient
    )
}

off_term <- function(family, key) {
    if (family == "contrast" && key == "ord") {
        return("noff01:post")
    }
    if (family == "contrast" && key == "onvunfl") {
        return(NA_character_)
    }
    "off01:post"
}

forest <- seq_len(nrow(SPECS)) |>
    purrr::map(function(i) {
        fam <- SPECS$family[i]
        key <- SPECS$key[i]
        m <- pull_model(fam, key)
        on_vals <- grab_term(m, "on01:post")
        off_term_name <- off_term(fam, key)
        off_vals <- if (is.na(off_term_name)) {
            c(est = NA_real_, se = NA_real_)
        } else {
            grab_term(m, off_term_name)
        }
        tibble::tibble(
            family = fam,
            key = key,
            label = SPECS$label[i],
            primary = SPECS$primary[i],
            grp = c("on", "off"),
            est = c(on_vals[["est"]], off_vals[["est"]]),
            se = c(on_vals[["se"]], off_vals[["se"]])
        ) |>
            dplyr::filter(!is.na(est))
    }) |>
    purrr::list_rbind() |>
    dplyr::mutate(lower = est - Z * se, upper = est + Z * se)

## Outcome-definition and at-risk-selection families for the topic gradient.
## Estimates are already in percentage points, so they bypass the loop.
ext_labels <- tibble::tribble(
    ~family, ~key, ~label, ~primary,
    "threshold", "gt30", ">30 days", TRUE,
    "threshold", "gt45", ">45 days", FALSE,
    "threshold", "gt60", ">60 days", FALSE,
    "threshold", "gt90", ">90 days", FALSE,
    "selection", "primary", "Issued contiguous continuations", TRUE,
    "selection", "due_date", "Delay from previous budget period end", FALSE
)
## Escape a leading ">" so ggtext does not read it as a markdown blockquote.
ext_labels$label <- dplyr::if_else(
    stringr::str_starts(ext_labels$label, ">"),
    paste0(intToUtf8(92L), ext_labels$label),
    ext_labels$label
)
topic_ext <- arrow::read_parquet(
    here::here("data", "sens_topic_extended_robustness.parquet")
) |>
    dplyr::transmute(
        family,
        key = spec,
        grp = dplyr::if_else(group == "on-topic", "on", "off"),
        est = pp,
        lower,
        upper
    ) |>
    dplyr::left_join(ext_labels, by = c("family", "key")) |>
    dplyr::select(family, key, label, primary, grp, est, lower, upper)
forest <- dplyr::bind_rows(forest, topic_ext)

## Save/Export ----
fs::dir_create(here::here("output"))
readr::write_csv(
    dplyr::select(forest, family, key, label, primary, grp, est, lower, upper),
    here::here("output", "figS09_topic_sensitivity_forest.csv")
)

## Figure ----
lev_tbl <- dplyr::bind_rows(SPECS, ext_labels) |>
    dplyr::mutate(
        disp = dplyr::if_else(primary, paste0("**", label, "**"), label)
    )
plot_df <- forest |>
    dplyr::mutate(
        fam = factor(FAM[family], levels = unname(FAM)),
        grp = factor(GLAB[grp], levels = unname(GLAB)),
        disp = factor(
            dplyr::if_else(primary, paste0("**", label, "**"), label),
            levels = rev(lev_tbl$disp)
        )
    )

dodge <- ggplot2::position_dodge(width = 0.55)
p <- ggplot2::ggplot(
    plot_df,
    ggplot2::aes(est, disp, color = grp, group = grp)
) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.7, color = "grey20") +
    ggplot2::geom_pointrange(
        ggplot2::aes(xmin = lower, xmax = upper),
        position = dodge,
        linewidth = 0.6,
        size = 0.4
    ) +
    ggplot2::scale_color_manual(values = GCOL, name = NULL) +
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
            "(percentage point change in delayed continuations, vs not flagged)"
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
        panel.grid.minor = ggplot2::element_blank(),
        legend.position = "bottom"
    )
save_fig("figS09_topic_sensitivity_forest", p, w = 9.5, h = 11.5)
