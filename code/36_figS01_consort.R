## 36_figS01_consort.R ----
##
## AI Use: The original version of this was human-made but Opus 4.8 was used
## extensively to tweak and refine the plot.
##
## Input:  data/segments.parquet
##         data/cohort_flagged.parquet
##         data/grant_text_segments.parquet
## Output: data/consort_flow.parquet
##         plots/figS01_consort.pdf
##         plots/figS01_consort.jpg
##         output/figS01_data.csv

## Imports ----
library(dplyr)
library(lubridate)
library(ggplot2)
library(ggtext)
library(glue)
library(arrow)
library(readr)
library(here)
source(here::here("code", "utils.R"))
source(here::here("code", "mk_nytimes.R"))

## Data ----
segments_df <- arrow::read_parquet(here::here("data", "segments.parquet")) |>
    dplyr::distinct(appl_id, .keep_all = TRUE)
cohort_df <- arrow::read_parquet(here::here("data", "cohort_flagged.parquet"))

prog_df <- arrow::read_parquet(
    here::here("data", "grant_text_segments.parquet"),
    col_select = c("appl_id", "prog_off")
) |>
    dplyr::transmute(appl_id_chr = as.character(appl_id), prog_off) |>
    dplyr::distinct(appl_id_chr, .keep_all = TRUE)

fmt <- function(x) {
    prettyNum(x, big.mark = ",")
}
sg_main <- function(df) {
    glue::glue(
        "N={fmt(nrow(df))} segments in ",
        "{fmt(dplyr::n_distinct(df$core))} unique grants"
    )
}
sg_excl <- function(df) {
    glue::glue(
        "{fmt(nrow(df))} segments / ",
        "{fmt(dplyr::n_distinct(df$core))} grants"
    )
}

s1 <- segments_df |>
    dplyr::filter(
        !intramural,
        award_type %in% c("1", "2", "5"),
        !is.na(bstart),
        !is.na(bend),
        !is.na(pend),
        !is.na(noa)
    )
badmeta <- setdiff(segments_df$appl_id, s1$appl_id)

s2 <- s1 |>
    dplyr::arrange(core, bstart, dplyr::desc(amount)) |>
    dplyr::distinct(core, bstart, .keep_all = TRUE)
dedup <- setdiff(s1$appl_id, s2$appl_id)
pull_date <- max(s2$noa, na.rm = TRUE)

pre <- s2 |>
    dplyr::filter(fy <= 2024) |>
    dplyr::pull(core) |>
    unique()

s3 <- s2 |>
    dplyr::arrange(core, bstart, supp_year) |>
    dplyr::group_by(core) |>
    dplyr::mutate(nt = dplyr::lead(award_type), nid = dplyr::lead(appl_id)) |>
    dplyr::ungroup() |>
    dplyr::mutate(
        cm = pend > (bend + 180),
        dd = bend + 1,
        cyr = lubridate::year(dd),
        iscomp = !is.na(nt) & nt %in% c("1", "2"),
        reason = dplyr::case_when(
            !cm ~ "final",
            iscomp ~ "competing",
            dd > pull_date ~ "notdue",
            cyr < 2012 | cyr > lubridate::year(pull_date) ~ "window",
            !(core %in% pre) ~ "origin",
            .default = "final"
        )
    )

later_tab <- s3 |> dplyr::transmute(appl_id, has_later = !is.na(nid))

rtab <- dplyr::bind_rows(
    tibble::tibble(appl_id = badmeta, reason = "badmeta"),
    tibble::tibble(appl_id = dedup, reason = "dedup"),
    s3 |> dplyr::select(appl_id, reason)
)

enr <- cohort_df |>
    dplyr::mutate(appl_id_chr = as.character(appl_id)) |>
    dplyr::left_join(prog_df, by = "appl_id_chr") |>
    dplyr::transmute(
        appl_id,
        isprim = is_primary_mech(activity),
        isiss = issued_cont & has_text & !is.na(gap),
        has_po = !is.na(prog_off),
        nbs = as.Date(next_bstart),
        nnoa = as.Date(next_noa),
        isflag = fl_noidx_any,
        mech = dplyr::case_when(
            is_primary_mech(activity) ~ "primary",
            grepl("^P", activity) ~ "center",
            activity == "U01" ~ "u01",
            grepl("^(R4[1-4]|U4[1-4]|UT|UB)", activity) ~ "sbir",
            grepl("^U", activity) ~ "ucoop",
            grepl("^(T|F|D43|R25|R90|R36|R38|R13)", activity) ~ "train",
            activity %in% c("K12", "KL2") ~ "k12",
            .default = "other"
        )
    )

disp <- segments_df |>
    dplyr::select(appl_id, core) |>
    dplyr::left_join(rtab, by = "appl_id") |>
    dplyr::left_join(enr, by = "appl_id") |>
    dplyr::left_join(later_tab, by = "appl_id") |>
    dplyr::mutate(
        reason = dplyr::if_else(
            appl_id %in% cohort_df$appl_id,
            "atrisk",
            reason
        )
    )

prep_reasons <- c("badmeta", "dedup")
notrisk_reasons <- c("final", "notdue", "origin", "competing", "window")
pull_date_t1 <- max(
    disp$nnoa[disp$reason == "atrisk" & disp$isprim & disp$isiss & disp$has_po],
    na.rm = TRUE
)
d_pre <- disp |> dplyr::filter(reason %in% prep_reasons)
d_clean <- disp |> dplyr::filter(!reason %in% prep_reasons)
d_notrisk <- disp |> dplyr::filter(reason %in% notrisk_reasons)
d_atrisk <- disp |> dplyr::filter(reason == "atrisk")
d_prim <- d_atrisk |> dplyr::filter(isprim)
d_iss <- d_prim |>
    dplyr::filter(isiss) |>
    dplyr::mutate(
        qend = lubridate::ceiling_date(
            lubridate::floor_date(nbs, "quarter"), "quarter"
        ) - lubridate::days(1),
        an_reason = dplyr::case_when(
            nbs < as.Date("2013-01-01") ~ "prewindow",
            qend + 30 > pull_date_t1 ~ "censor",
            !has_po ~ "nopo",
            .default = "analytic"
        )
    )
d_an <- d_iss |> dplyr::filter(an_reason == "analytic")
d_flag <- d_an |> dplyr::filter(isflag)
d_unflag <- d_an |> dplyr::filter(!isflag)
by_reason <- function(r) {
    disp |> dplyr::filter(reason == r)
}
by_mech <- function(m) {
    d_atrisk |> dplyr::filter(mech == m)
}
by_an <- function(r) {
    d_iss |> dplyr::filter(an_reason == r)
}
d_never <- d_prim |> dplyr::filter(!isiss)
d_never_none <- d_never |> dplyr::filter(!has_later)
d_never_nc <- d_never |> dplyr::filter(has_later)
d_an_excl <- d_iss |> dplyr::filter(an_reason != "analytic")

## Box labels ----
bull <- function(items) {
    paste0("\u2022 ", items, collapse = "<br>")
}
nn <- function(df) {
    glue::glue("{fmt(nrow(df))} / {fmt(dplyr::n_distinct(df$core))}")
}
nr <- function(r) {
    nn(by_reason(r))
}
nm <- function(m) {
    nn(by_mech(m))
}

lab_full <- glue::glue(
    "**NIH award segments, FY2012-2026**<br>{sg_main(disp)}"
)
lab_clean <- glue::glue("**Analyzable segments**<br>{sg_main(d_clean)}")
lab_atrisk <- glue::glue(
    "**At-risk segments (continuation due next)**<br>",
    "{sg_main(d_atrisk)}"
)
lab_prim <- glue::glue(
    "**Individual-investigator grants (R/K/DP)**<br>{sg_main(d_prim)}"
)
lab_iss <- glue::glue(
    "**Issued continuations (contiguous)**<br>{sg_main(d_iss)}"
)
lab_an <- glue::glue("**Analytic sample**<br>{sg_main(d_an)}")
lab_flag <- glue::glue(
    "**Flagged vocabulary**<br>",
    "{fmt(nrow(d_flag))} segments<br>",
    "{fmt(dplyr::n_distinct(d_flag$core))} grants"
)
lab_unflag <- glue::glue(
    "**Not flagged**<br>",
    "{fmt(nrow(d_unflag))} segments<br>",
    "{fmt(dplyr::n_distinct(d_unflag$core))} grants"
)

pre_items <- c(
    glue::glue("multi-component rows collapsed to parent ({nr('dedup')})"),
    glue::glue("missing project-end date ({nr('badmeta')})")
)
notrisk_items <- c(
    glue::glue("final budget period, no continuation due ({nr('final')})"),
    glue::glue("continuation not yet due by pull date ({nr('notdue')})"),
    glue::glue("first funded FY2025 or later ({nr('origin')})"),
    glue::glue("superseded by a competing award ({nr('competing')})"),
    glue::glue("continuation due before FY2012 ({nr('window')})")
)
mech_items <- c(
    glue::glue("training, fellowship, meeting ({nm('train')})"),
    glue::glue("other cooperative agreement, U ({nm('ucoop')})"),
    glue::glue("U01 cooperative agreement ({nm('u01')})"),
    glue::glue("center, P series ({nm('center')})"),
    glue::glue("SBIR / STTR ({nm('sbir')})"),
    glue::glue("other mechanisms, R24/R50/S/G ({nm('other')})"),
    glue::glue("institutional career, K12/KL2 ({nm('k12')})")
)
nocontig_items <- c(
    glue::glue("never issued, no later segment ({nn(d_never_none)})"),
    glue::glue(
        "later Type-5 issued, non-contiguous, >60 days ({nn(d_never_nc)})"
    )
)
analytic_items <- c(
    glue::glue("continuation due before 2013 ({nn(by_an('prewindow'))})"),
    glue::glue(
        "<30 days of follow-up after budget start ({nn(by_an('censor'))})"
    ),
    glue::glue(
        "no administering program official on record ({nn(by_an('nopo'))})"
    )
)

lab_e_pre_head <- glue::glue(
    "**Duplicated or missing data**<br>{sg_excl(d_pre)}"
)
lab_e_pre_body <- bull(pre_items)
lab_e_notrisk_head <- glue::glue(
    "**Not at risk of a due continuation**<br>{sg_excl(d_notrisk)}"
)
lab_e_notrisk_body <- bull(notrisk_items)
lab_e_mech_head <- glue::glue(
    "**Non-primary mechanism**<br>",
    "{sg_excl(dplyr::filter(d_atrisk, !isprim))}"
)
lab_e_mech_body <- bull(mech_items)
lab_e_nocontig_head <- glue::glue(
    "**No contiguous continuation by pull date**<br>{sg_excl(d_never)}"
)
lab_e_nocontig_body <- bull(nocontig_items)
lab_e_analytic_head <- glue::glue(
    "**Not in analytic sample**<br>{sg_excl(d_an_excl)}"
)
lab_e_analytic_body <- bull(analytic_items)

## Figure-data table ----
fig_data <- tibble::tibble(
    kind = c(
        rep("stage", 6), rep("split", 2),
        "exclusion_total", "exclusion_reason", "exclusion_reason",
        "exclusion_total", rep("exclusion_reason", 5),
        "exclusion_total", rep("exclusion_reason", 7),
        "exclusion_total", "exclusion_reason", "exclusion_reason",
        "exclusion_total", rep("exclusion_reason", 3)
    ),
    label = c(
        "NIH award segments, FY2012-2026",
        "Analyzable segments",
        "At-risk segments (continuation due next)",
        "Individual-investigator grants (R/K/DP)",
        "Issued continuations (contiguous)",
        "Analytic sample",
        "Flagged vocabulary",
        "Not flagged",
        "Duplicated or missing data",
        "multi-component rows collapsed to parent",
        "missing project-end date",
        "Not at risk of a due continuation",
        "final budget period, no continuation due",
        "continuation not yet due by pull date",
        "first funded FY2025 or later",
        "superseded by a competing award",
        "continuation due before FY2012",
        "Non-primary mechanism",
        "training, fellowship, meeting",
        "other cooperative agreement, U",
        "U01 cooperative agreement",
        "center, P series",
        "SBIR / STTR",
        "other mechanisms, R24/R50/S/G",
        "institutional career, K12/KL2",
        "No contiguous continuation by pull date",
        "never issued, no later segment",
        "later Type-5 issued, non-contiguous, >60 days",
        "Not in analytic sample",
        "continuation due before 2013",
        "<30 days of follow-up after budget start",
        "no administering program official on record"
    ),
    frame = list(
        disp, d_clean, d_atrisk, d_prim, d_iss, d_an, d_flag, d_unflag,
        d_pre, by_reason("dedup"), by_reason("badmeta"),
        d_notrisk, by_reason("final"), by_reason("notdue"),
        by_reason("origin"), by_reason("competing"), by_reason("window"),
        dplyr::filter(d_atrisk, !isprim), by_mech("train"), by_mech("ucoop"),
        by_mech("u01"), by_mech("center"), by_mech("sbir"), by_mech("other"),
        by_mech("k12"), d_never, d_never_none, d_never_nc,
        d_an_excl, by_an("prewindow"), by_an("censor"), by_an("nopo")
    )
) |>
    dplyr::mutate(
        n_segments = purrr::map_int(frame, nrow),
        n_grants = purrr::map_int(frame, \(d) dplyr::n_distinct(d$core))
    ) |>
    dplyr::select(-frame)

## Layout geometry ----
mx <- 3
mw <- 2.9
mh <- 0.72
main_y <- c(25.0, 21.46, 16.80, 11.42, 7.88, 4.90)
excl_y <- (main_y[-6] + main_y[-1]) / 2
pad_x <- 0.2
pad_top <- 0.22
indent <- 0.225
head_h <- 0.70
tw <- 1.4
toff <- 1.55
th <- 1.05
split_y <- 1.8
dist_y <- 3.5

main <- tibble::tibble(
    y = main_y,
    label = as.character(c(
        lab_full, lab_clean, lab_atrisk, lab_prim, lab_iss, lab_an
    ))
)
excl <- tibble::tibble(
    y = excl_y,
    xmin = 6.0,
    xmax = 11.6,
    eh = c(0.88, 1.48, 1.87, 0.88, 1.08),
    head = as.character(c(
        lab_e_pre_head, lab_e_notrisk_head, lab_e_mech_head,
        lab_e_nocontig_head, lab_e_analytic_head
    )),
    body = c(
        lab_e_pre_body, lab_e_notrisk_body, lab_e_mech_body,
        lab_e_nocontig_body, lab_e_analytic_body
    )
)
excl_body <- dplyr::filter(excl, !is.na(body))
term <- tibble::tibble(
    x = c(mx - toff, mx + toff),
    label = as.character(c(lab_flag, lab_unflag)),
    edge = c(jama[2], "grey40")
)

## Arrows ----
arr <- grid::arrow(length = grid::unit(0.16, "cm"), type = "closed")
trunk <- tibble::tibble(
    x = mx, xend = mx,
    y = main_y[-6] - mh, yend = main_y[-1] + mh
)
elbow <- tibble::tibble(
    x = mx, xend = excl$xmin, y = excl_y, yend = excl_y
)

## Plot ----
p <- ggplot2::ggplot() +
    ggplot2::geom_segment(
        data = trunk,
        ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
        arrow = arr,
        linewidth = 0.4,
        color = "grey45"
    ) +
    ggplot2::geom_segment(
        data = elbow,
        ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
        arrow = arr,
        linewidth = 0.35,
        color = "grey55"
    ) +
    ggplot2::geom_segment(
        ggplot2::aes(x = mx, xend = mx, y = main_y[6] - mh, yend = dist_y),
        linewidth = 0.4,
        color = "grey45"
    ) +
    ggplot2::geom_segment(
        ggplot2::aes(
            x = term$x[1],
            xend = term$x[2],
            y = dist_y,
            yend = dist_y
        ),
        linewidth = 0.4,
        color = "grey45"
    ) +
    ggplot2::geom_segment(
        data = term,
        ggplot2::aes(x = x, xend = x, y = dist_y, yend = split_y + th),
        arrow = arr,
        linewidth = 0.4,
        color = "grey45"
    ) +
    ggplot2::geom_rect(
        data = main,
        ggplot2::aes(
            xmin = mx - mw,
            xmax = mx + mw,
            ymin = y - mh,
            ymax = y + mh
        ),
        fill = "grey94",
        color = "grey40",
        linewidth = 0.4
    ) +
    ggplot2::geom_rect(
        data = excl,
        ggplot2::aes(xmin = xmin, xmax = xmax, ymin = y - eh, ymax = y + eh),
        fill = "white",
        color = "grey70",
        linewidth = 0.3
    ) +
    ggplot2::geom_rect(
        data = term,
        ggplot2::aes(
            xmin = x - tw,
            xmax = x + tw,
            ymin = split_y - th,
            ymax = split_y + th
        ),
        fill = "grey94",
        color = term$edge,
        linewidth = 0.6
    ) +
    ggtext::geom_richtext(
        data = main,
        mapping = ggplot2::aes(x = mx, y = y, label = label),
        size = 4.2, hjust = 0.5, vjust = 0.5, color = "grey10",
        family = "Arial Narrow", lineheight = 1.15, fill = NA,
        label.color = NA,
        label.padding = grid::unit(rep(0, 4), "pt")
    ) +
    ggtext::geom_richtext(
        data = excl,
        mapping = ggplot2::aes(
            x = xmin + pad_x, y = y + eh - pad_top, label = head
        ),
        size = 3.8, hjust = 0, vjust = 1, color = "grey20",
        family = "Arial Narrow", lineheight = 1.15, fill = NA,
        label.color = NA,
        label.padding = grid::unit(rep(0, 4), "pt")
    ) +
    ggtext::geom_richtext(
        data = excl_body,
        mapping = ggplot2::aes(
            x = xmin + pad_x + indent,
            y = y + eh - pad_top - head_h,
            label = body
        ),
        size = 3.8, hjust = 0, vjust = 1, color = "grey20",
        family = "Arial Narrow", lineheight = 1.15, fill = NA,
        label.color = NA,
        label.padding = grid::unit(rep(0, 4), "pt")
    ) +
    ggtext::geom_richtext(
        data = term,
        mapping = ggplot2::aes(x = x, y = split_y, label = label),
        size = 4.2, hjust = 0.5, vjust = 0.5, color = "grey10",
        family = "Arial Narrow", lineheight = 1.15, fill = NA,
        label.color = NA,
        label.padding = grid::unit(rep(0, 4), "pt")
    ) +
    ggplot2::coord_cartesian(
        xlim = c(-0.2, 12.0),
        ylim = c(0.5, 26.0),
        clip = "off"
    ) +
    ggplot2::labs(x = NULL, y = NULL) +
    mk_nytimes() +
    ggplot2::theme(
        axis.title.x = ggplot2::element_blank(),
        axis.title.y = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_blank(),
        axis.text.y = ggplot2::element_blank(),
        axis.ticks = ggplot2::element_blank(),
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank()
    )

## Save ----
save_fig("figS01_consort", p, w = 10, h = 13, scale = 0.92)
arrow::write_parquet(fig_data, here::here("data", "consort_flow.parquet"))
readr::write_csv(fig_data, here::here("output", "figS01_data.csv"))