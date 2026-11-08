## 17_build_validation_sample.R ----
##
## Draw the stratifed manual-coding frame that measures keyword-flag
## precision.
##
## Input:  data/cohort_flagged.parquet
##         data/grant_text.parquet
##         data/flagged_terms_2025.csv
## Output: data/validation_sample.parquet
##         topic_validation/validation_sample.csv

## Imports ----
library(dplyr)
library(stringr)
library(readr)
library(here)
library(arrow)
library(fs)
library(purrr)
source(here::here("code", "utils.R"))

## Options ----
set.seed(94158)
FORCE_REFRESH <- FALSE
OUT_PQ <- here::here("data", "validation_sample.parquet")

## Do not redraw: the manual labels are anchored to this exact sample.
if (file.exists(OUT_PQ) && !FORCE_REFRESH) {
    quit(save = "no")
}

## Constants ----
N_T <- 70L
N_PREST <- 220L
N_F <- 40L
ERA_N <- c(`2024` = 25L, `2022` = 15L, `2019` = 15L, `2015` = 15L)
## Sampling is by flag location, not category, so floor the gender cell.
## Gender-flag precision (the low-precision "gender" stem) is a headline
## estimate that needs an adequate cell.
GENDER_FLOOR <- 40L
SNIPPET_CHARS <- 20000L
CATLAB <- return_category_labels()

## Data ----
terms <- readr::read_csv(
    here::here("data", "flagged_terms_2025.csv"),
    show_col_types = FALSE
)
SRCH <- build_search_terms(terms)

cohort_flagged <- arrow::read_parquet(
    here::here("data", "cohort_flagged.parquet")
)
u25 <- cohort_flagged |>
    dplyr::filter(
        issued_cont,
        cohort_year == 2025,
        has_text,
        is_primary_mech(activity)
    ) |>
    dplyr::mutate(stratum = dplyr::case_when(
        fl_title_any ~ "T",
        fl_prim_any & !fl_title_any ~ "P_rest",
        fl_full_any & !fl_prim_any ~ "F",
        TRUE ~ NA_character_
    )) |>
    dplyr::filter(!is.na(stratum))
pop25 <- u25 |> dplyr::count(stratum, name = "pop")

## Draw ----
samp25 <- dplyr::bind_rows(
    dplyr::slice_sample(dplyr::filter(u25, stratum == "T"), n = N_T),
    dplyr::slice_sample(dplyr::filter(u25, stratum == "P_rest"), n = N_PREST),
    dplyr::slice_sample(dplyr::filter(u25, stratum == "F"), n = N_F)
) |>
    dplyr::left_join(pop25, by = "stratum") |>
    dplyr::group_by(stratum) |>
    dplyr::mutate(weight = pop / dplyr::n(), is_check = FALSE) |>
    dplyr::ungroup() |>
    dplyr::select(-pop)

used <- samp25$core
chk_list <- list()
for (y in names(ERA_N)) {
    yr <- as.integer(y)
    era_pop <- cohort_flagged |>
        dplyr::filter(
            issued_cont,
            cohort_year == yr,
            has_text,
            is_primary_mech(activity),
            fl_prim_any
        )
    pool <- dplyr::filter(era_pop, !core %in% used)
    draw <- dplyr::slice_sample(pool, n = ERA_N[[y]])
    used <- c(used, draw$core)
    chk_list[[y]] <- draw |>
        dplyr::mutate(
            stratum = paste0("chk", yr),
            weight = nrow(era_pop) / nrow(draw),
            is_check = TRUE
        )
}
samp <- dplyr::bind_rows(samp25, dplyr::bind_rows(chk_list))

## Assemble ----
grant_text <- arrow::read_parquet(here::here("data", "grant_text.parquet")) |>
    dplyr::filter(core %in% samp$core) |>
    dplyr::mutate(
        prim_txt = normalize_text(paste(title, terms, pref_terms)),
        full_txt = normalize_text(
            paste(title, terms, pref_terms, abstract, phr)
        ),
        index_terms = stringr::str_squish(
            paste(dplyr::coalesce(terms, ""), dplyr::coalesce(pref_terms, ""))
        ),
        phr = dplyr::coalesce(phr, "")
    )
samp <- samp |>
    dplyr::left_join(
        dplyr::select(
            grant_text,
            core,
            title,
            abstract,
            index_terms,
            phr,
            prim_txt,
            full_txt
        ),
        by = "core"
    )

trigger_txt <- dplyr::if_else(samp$stratum == "F",
                              samp$full_txt,
                              samp$prim_txt)
matches <- purrr::map(trigger_txt, \(t) match_terms(t, SRCH))
matched_cats <- purrr::map_chr(
    matches,
    \(x) paste(unname(CATLAB[x$cats]), collapse = "; ")
)
primary_cat <- unname(CATLAB[purrr::map_chr(matches, \(x) x$primary)])
samp <- samp |>
    dplyr::mutate(
        matched_terms = purrr::map_chr(matches, \(x) x$terms),
        matched_cats = matched_cats,
        primary_cat = primary_cat,
        n_matched = purrr::map_int(matches, \(x) x$n),
        cat_DEI = dplyr::if_else(stratum == "F", fl_full_DEI, fl_prim_DEI),
        cat_Gender = dplyr::if_else(
            stratum == "F",
            fl_full_Gender,
            fl_prim_Gender
        ),
        cat_Climate = dplyr::if_else(
            stratum == "F",
            fl_full_ClimateChange,
            fl_prim_ClimateChange
        ),
        cat_Vaccine = dplyr::if_else(
            stratum == "F",
            fl_full_VaccineHesitancy,
            fl_prim_VaccineHesitancy
        ),
        cat_Misinfo = dplyr::if_else(
            stratum == "F",
            fl_full_Misinformation,
            fl_prim_Misinformation
        ),
        is_title = fl_title_any
    )

gender_n <- sum(samp$cat_Gender[samp$stratum %in% c("T", "P_rest")])
if (gender_n < GENDER_FLOOR) {
    stop(sprintf("Gender cell %d < floor %d.", gender_n, GENDER_FLOOR))
}

strat_levels <- c("T", "P_rest", "F", paste0("chk", as.integer(names(ERA_N))))
out <- samp |>
    dplyr::arrange(is_check, factor(stratum, levels = strat_levels), core) |>
    dplyr::mutate(
        row_id = paste0("g", appl_id),
        late30 = as.integer(gap > 30),
        abstract = dplyr::if_else(
            stringr::str_length(abstract) > SNIPPET_CHARS,
            paste0(stringr::str_sub(abstract, 1, SNIPPET_CHARS), " [...]"),
            abstract
        )
    ) |>
    dplyr::select(
        row_id,
        stratum,
        is_check,
        cohort_year,
        weight,
        core,
        appl_id,
        ic,
        activity,
        late30,
        is_title,
        primary_cat,
        matched_cats,
        matched_terms,
        n_matched,
        cat_DEI,
        cat_Gender,
        cat_Climate,
        cat_Vaccine,
        cat_Misinfo,
        title,
        abstract,
        index_terms,
        phr
    )

## Save ----
fs::dir_create(here::here("topic_validation"))
arrow::write_parquet(out, OUT_PQ)
readr::write_csv(out, here::here("topic_validation", "validation_sample.csv"))
