## 24_build_classify_batchlist.R ----
##
## Build a fixed list to submit LLM classification batches out so that we can
## reliably resume *and* so we can add batches in the future if necessary. 
##
## Input:  data/cohort_flagged.parquet
##         data/grant_text.parquet
##         data/flagged_terms_2025.csv
## Output: data/classify_batchlist.parquet

## Imports ----
library(dplyr)
library(stringr)
library(readr)
library(here)
library(arrow)
library(purrr)
library(fs)
source(here::here("code", "utils.R"))

## Options ----
FORCE_REFRESH <- FALSE
OUT_PQ <- here::here("data", "classify_batchlist.parquet")

if (file.exists(OUT_PQ) && !FORCE_REFRESH) {
    quit(save = "no")
}

## Constants ----
SEED <- config::get("project_seed", file = here::here("config.yml"))
BATCH <- 40L
YEARS <- 2013:2026
DID_YEARS <- 2024:2025
CATLAB <- return_category_labels()

## Data ----
terms <- readr::read_csv(
    here::here("data", "flagged_terms_2025.csv"),
    show_col_types = FALSE
)
SRCH <- build_search_terms(terms)

cohort_flagged <- arrow::read_parquet(
    here::here("data", "cohort_flagged.parquet")
) |>
    dplyr::filter(
        issued_cont,
        has_text,
        !is.na(gap),
        is_primary_mech(activity),
        cohort_year %in% YEARS,
        fl_full_any
    )

core_years <- cohort_flagged |>
    dplyr::group_by(core) |>
    dplyr::summarize(
        did = any(cohort_year %in% DID_YEARS),
        maxyr = max(cohort_year),
        .groups = "drop"
    )
cores <- sort(core_years$core)

grant_text <- arrow::read_parquet(here::here("data", "grant_text.parquet")) |>
    dplyr::filter(core %in% cores) |>
    dplyr::mutate(prim_txt = normalize_text(paste(title, terms, pref_terms)))
matches <- purrr::map(grant_text$prim_txt, \(t) match_terms(t, SRCH))
view <- grant_text |>
    dplyr::transmute(
        row_id = core,
        category = purrr::map_chr(matches, \(x) {
            if (!length(x$cats)) {
                "(none)"
            } else {
                paste(unname(CATLAB[x$cats]), collapse = "; ")
            }
        }),
        matched_terms = purrr::map_chr(matches, \(x) x$terms),
        n_matched = purrr::map_int(matches, \(x) x$n),
        title,
        abstract
    ) |>
    dplyr::left_join(
        dplyr::rename(core_years, row_id = core),
        by = "row_id"
    )

set.seed(SEED)
view <- view |>
    dplyr::arrange(row_id) |>
    dplyr::mutate(rnd = stats::runif(dplyr::n())) |>
    dplyr::arrange(dplyr::desc(did), dplyr::desc(maxyr), rnd) |>
    dplyr::mutate(
        pos = dplyr::row_number(),
        batch_id = (pos - 1L) %/% BATCH,
        within_batch = (pos - 1L) %% BATCH + 1L,
        shuffle_seed = SEED
    ) |>
    dplyr::select(-rnd, -pos)

## Save ----
fs::dir_create(here::here("data"))
arrow::write_parquet(view, OUT_PQ)
