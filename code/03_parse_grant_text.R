## 03_parse_grant_text.R ----
##
## Parse the RePORTER API slices into tidy tables:
##      - one row per award segment (appl_id) and
##      - a per-grant collpase that prefers the parent record.
##
## Input:  data_raw/reporter_text/*.rds
## Output: data/grant_text_segments.parquet
##         data/grant_text.parquet

## Imports ----
library(carrier)
library(dplyr)
library(mirai)
library(purrr)
library(tibble)
library(fs)
library(here)
library(arrow)

## Constants ----
FORCE_REFRESH <- FALSE
RAW <- here::here("data_raw", "reporter_text")
SEG_PQ <- here::here("data", "grant_text_segments.parquet")
GT_PQ <- here::here("data", "grant_text.parquet")
N_WORKERS <- parallel::detectCores() - 2

## Helper functions ----

## Collapse a raw list field into a space-joined string (NA if empty).
flatten_field <- function(x) {
    if (is.null(x)) {
        return(NA_character_)
    }

    joined <- paste(unlist(x), collapse = " ")

    if (nzchar(trimws(joined))) {
        joined
    } else {
        NA_character_
    }
}

## Program-officer names, semicolon-joined.
get_po_names <- function(x) {
    if (is.null(x) || !length(x)) {
        return(NA_character_)
    }

    officer_names <- purrr::map_chr(x, \(p) p$full_name %||% NA_character_)

    paste(officer_names, collapse = "; ")
}

## Contact PI full name (fall back to the first listed PI).
get_contact_pi <- function(x) {
    if (is.null(x) || !length(x)) {
        return(NA_character_)
    }

    contact_pis <- purrr::keep(x, \(p) isTRUE(p$is_contact_pi))

    chosen_pi <- if (length(contact_pis)) {
        contact_pis[[1]]
    } else {
        x[[1]]
    }

    chosen_pi$full_name %||% NA_character_
}

## Parse one raw record into a tibble row.
parse_rec <- function(record) {
    tibble::tibble(
        appl_id = as.character(record$appl_id %||% NA),
        core = as.character(record$core_project_num %||% NA),
        subproj = as.character(record$subproject_id %||% NA),
        fy = as.integer(record$fiscal_year %||% NA),
        award_type = as.character(record$award_type %||% NA),
        activity = as.character(record$activity_code %||% NA),
        ic = as.character(
            record$agency_ic_admin$code %||%
                flatten_field(record$agency_ic_admin)
        ),
        noa = as.character(record$award_notice_date %||% NA),
        bstart = as.character(record$budget_start %||% NA),
        title = flatten_field(record$project_title),
        abstract = flatten_field(record$abstract_text),
        phr = flatten_field(record$phr_text),
        terms = flatten_field(record$terms),
        pref_terms = flatten_field(record$pref_terms),
        spend_cats = flatten_field(record$spending_categories_desc),
        study_sect = flatten_field(record$full_study_section),
        org_name = as.character(record$organization$org_name %||% NA),
        org_state = as.character(record$organization$org_state %||% NA),
        prog_off = get_po_names(record$program_officers),
        contact_pi = get_contact_pi(record$principal_investigators),
        foa = as.character(record$opportunity_number %||% NA)
    )
}

## Parse all records in one cached slice into a tibble.
parse_file <- function(slice_file) {
    readRDS(slice_file) |>
        purrr::map(parse_rec) |>
        purrr::list_rbind()
}

## Slices are independent, so they parse on a pool of background daemons. The
## crate carries the parsing helpers into each daemon, which starts empty.
parse_slice <- purrr::in_parallel(
    \(slice_file) parse_file(slice_file),
    parse_file = parse_file,
    parse_rec = parse_rec,
    flatten_field = flatten_field,
    get_po_names = get_po_names,
    get_contact_pi = get_contact_pi
)

## First non-NA value (for the per-core collapse).
get_first_non_na <- function(x) {
    x <- x[!is.na(x)]

    if (length(x)) {
        x[[1]]
    } else {
        NA_character_
    }
}

## Parse and save (skip-if-exists) ----
if (!fs::file_exists(SEG_PQ) || !fs::file_exists(GT_PQ) || FORCE_REFRESH) {
    mirai::daemons(N_WORKERS)

    segments <- fs::dir_ls(RAW, glob = "*.rds") |>
        purrr::map(parse_slice) |>
        purrr::list_rbind() |>
        dplyr::filter(!is.na(appl_id)) |>
        dplyr::distinct(appl_id, .keep_all = TRUE)

    mirai::daemons(0)

    arrow::write_parquet(segments, SEG_PQ, compression = "zstd")

    ## Collapse to one representative row per core.
    grant_text <- segments |>
        dplyr::mutate(pre2025 = fy <= 2024L, is_parent = is.na(subproj)) |>
        dplyr::arrange(
            core,
            dplyr::desc(is_parent),
            dplyr::desc(pre2025),
            dplyr::desc(fy)
        ) |>
        dplyr::summarize(
            src_fy = dplyr::first(fy),
            from_pre2025 = dplyr::first(pre2025),
            title = get_first_non_na(title),
            abstract = get_first_non_na(abstract),
            phr = get_first_non_na(phr),
            terms = get_first_non_na(terms),
            pref_terms = get_first_non_na(pref_terms),
            .by = core
        )

    arrow::write_parquet(grant_text, GT_PQ, compression = "snappy")
}
