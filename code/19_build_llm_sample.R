## 19_build_llm_sample.R ----
##
## Builds out the sampling frame for the LLM-vs-LLM comparison. To save on 
## token costs, we reuse the 400 used for human coding and rank every other
## flagged 2025-cohort grant behind them in random order. The panel codes
## the first 1,400 by rank. The human vs LLM accuracy is estimated on the
## original 400 while the LLM-vs-LLM measures are on the full sample
## (N=1400).
##
## Input:  data/cohort_flagged.parquet
##         data/validation_sample.parquet
##         data/grant_text.parquet
##         data/flagged_terms_2025.csv
## Output: data/validation_sample_llm.parquet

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
set.seed(20260706)
FORCE_REFRESH <- FALSE
OUT_PQ <- here::here("data", "validation_sample_llm.parquet")

## Do not re-rank or re-draw once written: the panel's labels are keyed to it.
## FORCE_REFRESH re-draws a fresh snapshot on purpose.
if (file.exists(OUT_PQ) && !FORCE_REFRESH) {
    quit(save = "no")
}

## Constants ----
SNIPPET_CHARS <- 20000L
CATLAB <- return_category_labels()
KEEP <- c(
    "master_rank",
    "human_coded",
    "row_id",
    "core",
    "ic",
    "activity",
    "cohort_year",
    "matched_cats",
    "matched_terms",
    "n_matched",
    "title",
    "abstract"
)

## Data ----
terms <- readr::read_csv(
    here::here("data", "flagged_terms_2025.csv"),
    show_col_types = FALSE
)
SRCH <- build_search_terms(terms)

cohort_flagged <- arrow::read_parquet(
    here::here("data", "cohort_flagged.parquet")
)
pop <- cohort_flagged |>
    dplyr::filter(
        issued_cont,
        cohort_year == 2025,
        has_text,
        is_primary_mech(activity),
        fl_prim_any
    ) |>
    dplyr::distinct(core, .keep_all = TRUE)

human <- arrow::read_parquet(here::here("data", "validation_sample.parquet"))

## Flagged-primary-2025 cores not in the human 400 ----
ext_cores <- setdiff(pop$core, human$core)
grant_text <- arrow::read_parquet(here::here("data", "grant_text.parquet")) |>
    dplyr::filter(core %in% ext_cores) |>
    dplyr::transmute(
        core,
        title,
        abstract,
        prim_txt = normalize_text(paste(title, terms, pref_terms))
    )
ext <- pop |>
    dplyr::filter(core %in% ext_cores) |>
    dplyr::select(core, appl_id, ic, activity, cohort_year) |>
    dplyr::left_join(grant_text, by = "core")

matches <- purrr::map(ext$prim_txt, \(t) match_terms(t, SRCH))
ext <- ext |>
    dplyr::mutate(
        row_id = paste0("g", appl_id),
        human_coded = FALSE,
        matched_cats = purrr::map_chr(
            matches,
            \(x) paste(unname(CATLAB[x$cats]), collapse = "; ")
        ),
        matched_terms = purrr::map_chr(matches, \(x) x$terms),
        n_matched = purrr::map_int(matches, \(x) x$n),
        abstract = dplyr::if_else(
            stringr::str_length(abstract) > SNIPPET_CHARS,
            paste0(stringr::str_sub(abstract, 1, SNIPPET_CHARS), " [...]"),
            abstract
        )
    )

## Assemble ----
human_ranked <- human |>
    dplyr::mutate(human_coded = TRUE, master_rank = dplyr::row_number()) |>
    dplyr::select(dplyr::all_of(KEEP))
ext_ranked <- ext |>
    dplyr::slice_sample(prop = 1) |>
    dplyr::mutate(master_rank = nrow(human_ranked) + dplyr::row_number()) |>
    dplyr::select(dplyr::all_of(KEEP))
out <- dplyr::bind_rows(human_ranked, ext_ranked) |>
    dplyr::arrange(master_rank)

## Save ----
fs::dir_create(here::here("data"))
arrow::write_parquet(out, OUT_PQ)
