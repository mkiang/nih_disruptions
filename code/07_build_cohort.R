## 07_build_cohort.R ----
##
## Build the at-risk noncompeting-continuation cohort from the award segments
## and compute each continuation's funding gap. A continuation is due after
## a segment with committed years remaining, and counts as issued when the 
## next segment is a contiguous Type 5 (within 60 days).
##
## Input:  data/segments.parquet
##         data/alltype_segments.parquet
## Output: data/atrisk_cohort.parquet

## Imports ----
library(dplyr)
library(lubridate)
library(here)
library(arrow)

## Constants ----
SEGMENTS_PQ <- here::here("data", "segments.parquet")
ALLTYPE_PQ <- here::here("data", "alltype_segments.parquet")
COHORT_PQ <- here::here("data", "atrisk_cohort.parquet")
CONTIGUITY_WINDOW <- 60
NOT_A_SUCCESSOR <- "3"    ## Supplements are not continuations

## Load segments ----
## Multi-project awards (P30/P01/U54/U19/P50, etc) return each component as
## its own row sharing the same core and budget start. Collapse to the parent
## (largest amount) before the lead() continuation logic.
seg <- arrow::read_parquet(SEGMENTS_PQ) |>
    dplyr::filter(
        !intramural,
        award_type %in% c("1", "2", "5"),
        !is.na(bstart),
        !is.na(bend),
        !is.na(pend),
        !is.na(noa)
    ) |>
    dplyr::arrange(core, bstart, dplyr::desc(amount)) |>
    dplyr::distinct(core, bstart, .keep_all = TRUE)

## The censoring boundary is the max observed award-notice date.
PULL_DATE <- max(seg$noa, na.rm = TRUE)

pre2025_cores <- seg |>
    dplyr::filter(fy <= 2024) |>
    dplyr::distinct(core) |>
    dplyr::pull(core)

## Build the at-risk continuation cohort ----
seg <- seg |>
    dplyr::arrange(core, bstart, supp_year) |>
    dplyr::group_by(core) |>
    dplyr::mutate(
        next_type = dplyr::lead(award_type),
        next_bstart = dplyr::lead(bstart),
        next_noa = dplyr::lead(noa)
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
        committed_more = pend > (bend + 180),
        due_date = bend + 1,
        cohort_year = lubridate::year(due_date),
        next_contig = !is.na(next_bstart) &
            abs(as.numeric(next_bstart - due_date)) <= CONTIGUITY_WINDOW,
        issued_cont = next_contig & next_type == "5",
        is_competing = !is.na(next_type) & next_type %in% c("1", "2"),
        gap = dplyr::if_else(
            issued_cont,
            as.numeric(next_noa - next_bstart),
            NA_real_
        )
    )

## Recover continuations funded under an unrequested application type ----
## The segment table holds application types 1, 2, and 5 only, so a
## continuation issued as a change of grantee institution, a change of
## organization status, or an extension is missing from it. 
recovered <- arrow::read_parquet(ALLTYPE_PQ) |>
    dplyr::filter(award_type != NOT_A_SUCCESSOR, noa <= PULL_DATE) |>
    dplyr::select(core, rec_bstart = bstart, rec_noa = noa)

recovered_next <- seg |>
    dplyr::select(appl_id, core, due_date) |>
    dplyr::inner_join(recovered, by = "core", relationship = "many-to-many") |>
    dplyr::filter(
        abs(as.numeric(rec_bstart - due_date)) <= CONTIGUITY_WINDOW
    ) |>
    dplyr::slice_min(rec_bstart, by = appl_id, n = 1L, with_ties = FALSE) |>
    dplyr::select(appl_id, rec_bstart, rec_noa)

seg <- seg |>
    dplyr::left_join(recovered_next, by = "appl_id") |>
    dplyr::mutate(
        recovered_cont = !issued_cont & !is.na(rec_bstart),
        issued_cont = issued_cont | recovered_cont,
        next_contig = next_contig | recovered_cont,
        next_bstart = dplyr::if_else(recovered_cont, rec_bstart, next_bstart),
        next_noa = dplyr::if_else(recovered_cont, rec_noa, next_noa),
        gap = dplyr::if_else(
            recovered_cont,
            as.numeric(rec_noa - rec_bstart),
            gap
        )
    ) |>
    dplyr::select(-rec_bstart, -rec_noa)

cohort <- seg |>
    dplyr::filter(
        committed_more,
        due_date <= PULL_DATE,
        !is_competing,
        core %in% pre2025_cores,
        cohort_year >= 2012,
        cohort_year <= lubridate::year(PULL_DATE)
    )

## Save ----
arrow::write_parquet(cohort, COHORT_PQ)
