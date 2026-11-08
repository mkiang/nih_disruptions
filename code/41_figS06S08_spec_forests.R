## 41_figS06S08_spec_forests.R ----
##
## Alternative-specification forests for BOTH difference-in-differences
## (merged from the former flagged figS04 and topic figS06 scripts, which were
## near-duplicates). Each panel shows the DiD estimate across every model
## specification in return_model_specs().
##
## Input:  data/model_objects/did_forest_q.rds
##         data/model_objects/did_forest_a.rds
##         data/model_objects/topic_did_forest_q.rds
## Output: output/figS06_spec_forest.csv + plots/figS06_spec_forest.{pdf,jpg}
##         output/figS08_topic_spec_forest.csv + plots/figS08_topic_spec_forest.{pdf,jpg}

## Imports ----
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggtext)
library(readr)
library(fs)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "mk_nytimes.R"))

## Constants ----
LAB <- return_model_specs()$label
LAB_disp <- LAB
LAB_disp[["s09"]] <- paste0("**", LAB[["s09"]], "**")
Z <- stats::qnorm(0.975)

## Extract one DiD term from a named list of fits, NA if the term was dropped ----
grab_term <- function(mods, term) {
    do.call(rbind, lapply(names(mods), function(k) {
        ct <- mods[[k]]$coeftable
        if (term %in% rownames(ct)) {
            data.frame(
                model = k,
                est = 100 * ct[term, "Estimate"],
                se = 100 * ct[term, "Std. Error"]
            )
        } else {
            data.frame(model = k, est = NA_real_, se = NA_real_)
        }
    }))
}

## Alternating shaded bands, one per specification ----
make_bands <- function(n) {
    data.frame(
        ymin = seq_len(n) - 0.5,
        ymax = seq_len(n) + 0.5
    )[seq_len(n) %% 2 == 1, ]
}

base_forest_theme <- function(p) {
    p +
        ggplot2::scale_x_continuous(
            expand = ggplot2::expansion(mult = c(0.05, 0.08))
        ) +
        ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = 0.5)) +
        mk_nytimes() +
        border +
        efig_text +
        ggplot2::theme(
            axis.text.y = ggtext::element_markdown(size = 14),
            panel.grid.major.x = ggplot2::element_line(
                color = "grey55",
                linewidth = 0.3
            ),
            panel.grid.major.y = ggplot2::element_blank(),
            panel.grid.minor.y = ggplot2::element_blank(),
            legend.position = "bottom"
        )
}

dodge <- ggplot2::position_dodge(width = 0.55)
bands <- make_bands(length(LAB))
fs::dir_create(here::here("output"))

## Panel A: flagged DiD, quarterly and annual (figS06) ----
QCOL <- "#24796C"
ACOL <- "#CC61B0"
QLAB <- "Quarterly"
ALAB <- "Annual (excludes 2026)"

mq <- grab_term(readRDS(here::here("data", "model_objects", "did_forest_q.rds")), "flag01:post")
ma <- grab_term(readRDS(here::here("data", "model_objects", "did_forest_a.rds")), "flag01:post")

flag_forest <- data.frame(
    model = mq$model,
    label = LAB[mq$model],
    est_q = mq$est,
    lower_q = mq$est - Z * mq$se,
    upper_q = mq$est + Z * mq$se,
    est_a = ma$est,
    lower_a = ma$est - Z * ma$se,
    upper_a = ma$est + Z * ma$se
)
rownames(flag_forest) <- NULL
readr::write_csv(flag_forest, here::here("output", "figS06_spec_forest.csv"))

flag_fd <- flag_forest |>
    tidyr::pivot_longer(
        cols = -c(model, label),
        names_to = c(".value", "res"),
        names_sep = "_"
    ) |>
    dplyr::mutate(
        label = factor(unname(LAB_disp[model]), levels = unname(rev(LAB_disp))),
        res = factor(
            dplyr::recode(res, q = QLAB, a = ALAB),
            levels = c(QLAB, ALAB)
        )
    )

p_flag <- ggplot2::ggplot(
    flag_fd,
    ggplot2::aes(est, label, color = res, group = res)
) +
    ggplot2::geom_rect(
        data = bands,
        ggplot2::aes(ymin = ymin, ymax = ymax),
        xmin = -Inf,
        xmax = Inf,
        inherit.aes = FALSE,
        fill = "grey85",
        alpha = 0.6
    ) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.7, color = "grey20") +
    ggplot2::geom_pointrange(
        ggplot2::aes(xmin = lower, xmax = upper),
        position = dodge,
        linewidth = 0.6,
        size = 0.4
    ) +
    ggplot2::scale_color_manual(
        values = setNames(c(QCOL, ACOL), c(QLAB, ALAB)),
        name = NULL
    ) +
    ggplot2::labs(
        x = paste0(
            "Adjusted difference-in-differences estimate\n",
            "(percentage point change in delayed continuations)"
        ),
        y = "Specification"
    )
save_fig("figS06_spec_forest", base_forest_theme(p_flag), w = 9, h = 6.5)

## Panel B: topic DiD, off- and on-topic vs not flagged (figS08) ----
GLAB <- c(off = "Flagged, not-on-topic", on = "Flagged, on-topic")
GCOL <- setNames(c(col_offtopic, col_ontopic), unname(GLAB))

mods_q <- readRDS(here::here("data", "model_objects", "topic_did_forest_q.rds"))
topic_forest <- dplyr::bind_rows(
    dplyr::mutate(grab_term(mods_q, "off01:post"), grp = "off"),
    dplyr::mutate(grab_term(mods_q, "on01:post"), grp = "on")
) |>
    dplyr::mutate(
        label = LAB[model],
        lower = est - Z * se,
        upper = est + Z * se
    )
readr::write_csv(
    dplyr::select(topic_forest, model, grp, label, est, lower, upper),
    here::here("output", "figS08_topic_spec_forest.csv")
)

topic_fd <- topic_forest |>
    dplyr::mutate(
        label = factor(unname(LAB_disp[model]), levels = unname(rev(LAB_disp))),
        grp = factor(GLAB[grp], levels = unname(GLAB))
    )

p_topic <- ggplot2::ggplot(
    topic_fd,
    ggplot2::aes(est, label, color = grp, group = grp)
) +
    ggplot2::geom_rect(
        data = bands,
        ggplot2::aes(ymin = ymin, ymax = ymax),
        xmin = -Inf,
        xmax = Inf,
        inherit.aes = FALSE,
        fill = "grey85",
        alpha = 0.6
    ) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.7, color = "grey20") +
    ggplot2::geom_pointrange(
        ggplot2::aes(xmin = lower, xmax = upper),
        position = dodge,
        linewidth = 0.6,
        size = 0.4
    ) +
    ggplot2::scale_color_manual(values = GCOL, name = NULL) +
    ggplot2::labs(
        x = paste0(
            "Adjusted difference-in-differences estimate\n",
            "(percentage point change in delayed continuations, vs not flagged)"
        ),
        y = "Specification"
    )
save_fig("figS08_topic_spec_forest", base_forest_theme(p_topic), w = 9, h = 6.5)
