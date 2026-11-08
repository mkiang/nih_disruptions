## 08_flag_terms.R ----
##
## Flag grants whose text contains administration-disfavored vocabluary, then
## merge the flags onto the at-risk cohort.
##
## Input:  data/flagged_terms_2025.csv
##         data/grant_text_segments.parquet
##         data/atrisk_cohort.parquet
## Output: data/text_flags.parquet
##         data/cohort_flagged.parquet

## Imports ----
library(dplyr)
library(stringr)
library(stringi)
library(tibble)
library(purrr)
library(furrr)
library(future.mirai)
library(readr)
library(fs)
library(arrow)
library(duckdb)
library(DBI)
library(here)
source(here::here("code", "utils.R"))

## Constants ----
TERMS_CSV <- here::here("data", "flagged_terms_2025.csv")
SEG_PQ <- here::here("data", "grant_text_segments.parquet")
COHORT_PQ <- here::here("data", "atrisk_cohort.parquet")
FLAGGED_PQ <- here::here("data", "cohort_flagged.parquet")
CACHE_PQ <- here::here("data", "text_flags.parquet")
N_WORKERS <- min(4L, max(1L, parallel::detectCores() - 2L))
N_BATCH <- 60L

## Build the fixed-string search table ----
terms <- readr::read_csv(TERMS_CSV, show_col_types = FALSE)
CATS <- sort(unique(terms$category))
SRCH <- terms |>
    dplyr::mutate(
        acronym = !stringr::str_detect(term, " ") &
            term == toupper(term) &
            stringr::str_detect(term, "[A-Z]"),
        nterm = stringr::str_trim(normalize_text(term)),
        s = dplyr::if_else(
            acronym,
            paste0(" ", nterm, " "),
            paste0(" ", nterm)
        )
    )

## Low-precision bare stems fire on sex-as-a-biological-variable science
## and training boilerplate. The high-precision bucket drops them. Multiword
## phrases that contain them (e.g. "health equit") are separate, kept terms.
LOWPREC <- c(
    "gender",
    "equit",
    "inequit",
    "minorit",
    "underrepresent",
    "justice"
)
SRCH_HP <- SRCH |> dplyr::filter(!term %in% LOWPREC)

## A hash of the term definition. If it changes, every cached flag is stale.
TERMS_HASH <- as.character(openssl::md5(serialize(
    list(SRCH$s, SRCH$category, sort(LOWPREC)), NULL
)))

make_pat <- function(srch) {
    sapply(CATS, \(c) {
        ss <- srch$s[srch$category == c]
        if (!length(ss)) {
            NA_character_
        } else {
            paste0(ss, collapse = "|")
        }
    })
}
PAT <- make_pat(SRCH)
PAT_HP <- make_pat(SRCH_HP)

## Flag helpers ----

build_buckets <- function(d) {
    t_title <- normalize_text(d$title)
    t_terms <- normalize_text(paste(d$terms, d$pref_terms))
    t_absphr <- normalize_text(paste(d$abstract, d$phr))
    list(
        txt_title = t_title,
        txt_prim = paste0(t_title, t_terms),
        txt_full = paste0(t_title, t_terms, t_absphr),
        txt_noidx = paste0(t_title, t_absphr)
    )
}

flag_bucket <- function(x, prefix, patt = PAT) {
    out <- lapply(CATS, \(c) {
        p <- patt[[c]]

        if (is.na(p)) {
            return(rep(FALSE, length(x)))
        }

        stringi::stri_detect_regex(x, p)
    })
    names(out) <- paste0(prefix, "_", gsub(" ", "", CATS))

    out <- tibble::as_tibble(out)
    out[[paste0(prefix, "_any")]] <- Reduce(`|`, out)
    out
}

flag_texts <- function(d) {
    b <- build_buckets(d)
    dplyr::bind_cols(
        flag_bucket(b$txt_title, "fl_title", PAT),
        flag_bucket(b$txt_prim, "fl_prim", PAT),
        flag_bucket(b$txt_full, "fl_full", PAT),
        flag_bucket(b$txt_noidx, "fl_noidx", PAT),
        flag_bucket(b$txt_prim, "fl_hiprec", PAT_HP)
    )
}

## Select the anchor segments and pull their text ----
con <- DBI::dbConnect(duckdb::duckdb())
anchors <- DBI::dbGetQuery(con, sprintf(
    "WITH seg AS (
         SELECT appl_id, core, fy, award_type, title, abstract, phr, terms, pref_terms,
                (subproj IS NULL) AS is_parent,
                md5(concat_ws('|', title, abstract, phr, terms, pref_terms)) AS txt_hash
         FROM read_parquet('%s')
         WHERE fy <= 2024
           AND core IN (SELECT DISTINCT core FROM read_parquet('%s'))
     ),
     recent AS (
         SELECT *, ROW_NUMBER() OVER (
             PARTITION BY core ORDER BY is_parent DESC, fy DESC, appl_id DESC
         ) AS rn FROM seg
     ),
     firstseg AS (
         SELECT *, ROW_NUMBER() OVER (
             PARTITION BY core
             ORDER BY (award_type = '1') DESC, is_parent DESC, fy ASC, appl_id ASC
         ) AS rn FROM seg
     )
     SELECT 'recent' AS anchor, core, fy, txt_hash,
            title, abstract, phr, terms, pref_terms
     FROM recent WHERE rn = 1
     UNION ALL
     SELECT 'first' AS anchor, core, fy, txt_hash,
            title, abstract, phr, terms, pref_terms
     FROM firstseg WHERE rn = 1",
    SEG_PQ,
    COHORT_PQ
))
DBI::dbDisconnect(con, shutdown = TRUE)

## Reuse cached flags for unchanged texts, flag only the rest ----
distinct_texts <- anchors |>
    dplyr::distinct(txt_hash, .keep_all = TRUE) |>
    dplyr::select(txt_hash, title, abstract, phr, terms, pref_terms)

anchor_map <- dplyr::select(anchors, anchor, core, fy, txt_hash)
rm(anchors)
gc()

cached <- if (fs::file_exists(CACHE_PQ)) {
    arrow::read_parquet(CACHE_PQ) |>
        dplyr::filter(terms_hash == TERMS_HASH)
} else {
    NULL
}

reuse <- if (!is.null(cached) && nrow(cached)) {
    dplyr::semi_join(cached, distinct_texts, by = "txt_hash")
} else {
    NULL
}

to_flag <- if (!is.null(reuse) && nrow(reuse)) {
    dplyr::anti_join(distinct_texts, reuse, by = "txt_hash")
} else {
    distinct_texts
}

## Flag the to-do texts in balanced parallel batches ----
new_flags <- if (nrow(to_flag)) {
    future::plan(future.mirai::mirai_multisession, workers = N_WORKERS)

    batch <- (seq_len(nrow(to_flag)) - 1L) %% N_BATCH
    out <- furrr::future_map(
        split(to_flag, batch),
        \(ch) dplyr::bind_cols(dplyr::select(ch, txt_hash), flag_texts(ch)),
        .options = furrr::furrr_options(
            globals = c(
                "flag_texts", "build_buckets", "flag_bucket",
                "normalize_text", "PAT", "PAT_HP", "CATS"
            ),
            packages = c("dplyr", "tibble", "stringr", "stringi")
        )
    )

    future::plan("sequential")

    out |>
        dplyr::bind_rows() |>
        dplyr::mutate(terms_hash = TERMS_HASH)
} else {
    NULL
}

## Combine and rewrite the cache ----
cache_flags <- dplyr::bind_rows(reuse, new_flags)
arrow::write_parquet(cache_flags, CACHE_PQ)

## Derive the per-core recent and first anchor flags ----
flag_cols <- setdiff(names(cache_flags), c("txt_hash", "terms_hash"))
anchor_flags <- anchor_map |>
    dplyr::left_join(
        dplyr::select(cache_flags, -terms_hash),
        by = "txt_hash"
    )

recent_flags <- anchor_flags |>
    dplyr::filter(anchor == "recent") |>
    dplyr::transmute(
        core,
        src_fy = fy,
        from_pre2025 = TRUE,
        dplyr::across(dplyr::all_of(flag_cols))
    )

first_flags <- anchor_flags |>
    dplyr::filter(anchor == "first") |>
    dplyr::select(core, dplyr::all_of(flag_cols)) |>
    dplyr::rename_with(\(nm) paste0(nm, "_first"), dplyr::all_of(flag_cols))

## Merge both anchors onto the at-risk cohort (join by core) ----
cohort_flagged <- arrow::read_parquet(COHORT_PQ) |>
    dplyr::left_join(recent_flags, by = "core") |>
    dplyr::left_join(first_flags, by = "core") |>
    dplyr::mutate(has_text = !is.na(fl_noidx_any))

## Save ----
arrow::write_parquet(cohort_flagged, FLAGGED_PQ)
