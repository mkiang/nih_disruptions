## 91_compare_pulls.R ----
##
## Record-level agreement between the award-notice-month cache and the
## fiscal-year-by-IC cache, and support-year continuity within grant series
## measured identically on both.
##
## Input:  data_raw/reporter_text/
##         data_raw/reporter_text_verify_20260826/
##         data/analytic_sample.parquet
## Output: data/verify_pull_summary.parquet
##         data/verify_pull_discordant.parquet
##         data/verify_page_geometry.parquet
##         data/verify_duplicates.parquet
##         data/verify_gap_years.parquet
##         data/verify_october.parquet

## Imports ----
library(arrow)
library(dplyr)
library(fs)
library(here)
library(lubridate)
library(purrr)
library(tibble)
library(tidyr)
source(here::here("code", "utils.R"))

## Constants ----
CACHE_MONTH <- here::here("data_raw", "reporter_text")
CACHE_FY_IC <- here::here("data_raw", "reporter_text_verify_20260826")
COMPARE_YEARS <- 2012:2025
COMPARE_TYPES <- c("1", "2", "5")
NOA_FLOOR <- as.Date("2011-10-01")
NOA_CEILING <- as.Date("2026-06-30")
PAGE_SIZE <- 500L

## Helper functions ----

parse_slice <- function(slice_file) {
    records <- readRDS(slice_file)

    if (!length(records)) {
        return(NULL)
    }

    get_chr <- function(field) {
        purrr::map_chr(
            records,
            \(x) as.character(x[[field]] %||% NA_character_)
        )
    }

    tibble::tibble(
        appl_id = get_chr("appl_id"),
        core = get_chr("core_project_num"),
        fy = purrr::map_int(
            records,
            \(x) as.integer(x[["fiscal_year"]] %||% NA)
        ),
        award_type = get_chr("award_type"),
        activity = get_chr("activity_code"),
        subproj = get_chr("subproject_id"),
        noa = as.Date(substr(get_chr("award_notice_date"), 1, 10)),
        supp_year = purrr::map_int(
            records,
            \(x) as.integer(x$project_num_split$support_year %||% NA)
        )
    )
}

read_cache <- function(cache_dir) {
    fs::dir_ls(cache_dir, glob = "*.rds") |>
        purrr::map(parse_slice) |>
        purrr::list_rbind() |>
        dplyr::mutate(
            noa_month = lubridate::floor_date(noa, "month"),
            is_parent = is.na(subproj),
            primary_mech = is_primary_mech(activity)
        )
}

restrict_comparable <- function(df) {
    df |>
        dplyr::filter(
            fy %in% COMPARE_YEARS,
            award_type %in% COMPARE_TYPES,
            !is.na(noa),
            noa >= NOA_FLOOR,
            noa <= NOA_CEILING
        )
}

supp_year_holes <- function(df) {
    df |>
        restrict_comparable() |>
        dplyr::filter(!is.na(supp_year), is_parent, primary_mech) |>
        dplyr::distinct(core, supp_year) |>
        dplyr::group_by(core) |>
        dplyr::summarize(
            n_supp_years_observed = dplyr::n(),
            supp_year_span = max(supp_year) - min(supp_year) + 1L,
            .groups = "drop"
        ) |>
        dplyr::mutate(
            n_interior_holes = supp_year_span - n_supp_years_observed
        )
}

october_counts <- function(df, label) {
    df |>
        restrict_comparable() |>
        dplyr::filter(lubridate::month(noa) == 10L, is_parent) |>
        dplyr::count(
            year = lubridate::year(noa),
            award_type,
            name = "n_records"
        ) |>
        tidyr::complete(
            year = 2012:2025,
            award_type = COMPARE_TYPES,
            fill = list(n_records = 0L)
        ) |>
        dplyr::mutate(cache = label)
}

## Data ----
month_df <- read_cache(CACHE_MONTH)
fy_ic_df <- read_cache(CACHE_FY_IC)
analytic_ids <- arrow::read_parquet(
    here::here("data", "analytic_sample.parquet"),
    col_select = "appl_id"
)$appl_id

page_geometry_df <- month_df |>
    dplyr::count(noa_month, award_type, name = "n_slice") |>
    dplyr::mutate(
        n_pages = ceiling(n_slice / PAGE_SIZE),
        multi_page = n_pages > 1L
    )

## Comparison ----
month_cmp <- restrict_comparable(month_df)
fy_ic_cmp <- restrict_comparable(fy_ic_df)

discordant_df <- dplyr::bind_rows(
    dplyr::anti_join(month_cmp, fy_ic_cmp, by = "appl_id") |>
        dplyr::mutate(
            present_in = "month_cache_only",
            in_other_cache = appl_id %in% fy_ic_df$appl_id
        ),
    dplyr::anti_join(fy_ic_cmp, month_cmp, by = "appl_id") |>
        dplyr::mutate(
            present_in = "fy_ic_cache_only",
            in_other_cache = appl_id %in% month_df$appl_id
        )
) |>
    dplyr::left_join(
        dplyr::select(
            page_geometry_df,
            noa_month,
            award_type,
            n_pages,
            multi_page
        ),
        by = c("noa_month", "award_type")
    ) |>
    dplyr::mutate(
        n_pages = dplyr::coalesce(n_pages, 0L),
        multi_page = dplyr::coalesce(multi_page, FALSE),
        in_analytic_sample = appl_id %in% analytic_ids
    )

## Duplicated application IDs and the position of each copy ----
duplicates_df <- month_df |>
    dplyr::group_by(noa_month, award_type) |>
    dplyr::mutate(position_in_slice = dplyr::row_number()) |>
    dplyr::group_by(appl_id) |>
    dplyr::filter(dplyr::n() > 1L) |>
    dplyr::ungroup() |>
    dplyr::mutate(
        in_comparable_set = appl_id %in% month_cmp$appl_id,
        at_page_boundary = position_in_slice %% PAGE_SIZE %in% c(0L, 1L)
    ) |>
    dplyr::select(
        appl_id,
        noa_month,
        award_type,
        position_in_slice,
        at_page_boundary,
        in_comparable_set
    )

## Support-year continuity, measured identically on both caches ----
month_holes <- supp_year_holes(month_df)
fy_ic_holes <- supp_year_holes(fy_ic_df)

gap_years_df <- dplyr::full_join(
    dplyr::select(month_holes, core, holes_month = n_interior_holes),
    dplyr::select(fy_ic_holes, core, holes_fy_ic = n_interior_holes),
    by = "core"
) |>
    dplyr::mutate(
        delta = holes_fy_ic - holes_month,
        in_both_caches = !is.na(holes_month) & !is.na(holes_fy_ic)
    )

## October slices, both caches ----
october_df <- dplyr::bind_rows(
    october_counts(month_df, "month"),
    october_counts(fy_ic_df, "fy_ic")
)

## Summary ----
fy_ic_only <- dplyr::filter(
    discordant_df,
    present_in == "fy_ic_cache_only"
)
month_only <- dplyr::filter(
    discordant_df,
    present_in == "month_cache_only"
)

summary_df <- tibble::tibble(
    n_month_records = nrow(month_df),
    n_fy_ic_records = nrow(fy_ic_df),
    n_month_comparable = nrow(month_cmp),
    n_fy_ic_comparable = nrow(fy_ic_cmp),
    n_month_comparable_ids = dplyr::n_distinct(month_cmp$appl_id),
    n_fy_ic_comparable_ids = dplyr::n_distinct(fy_ic_cmp$appl_id),
    n_fy_ic_only = nrow(fy_ic_only),
    n_fy_ic_only_multipage = sum(fy_ic_only$multi_page),
    n_fy_ic_only_singlepage = sum(!fy_ic_only$multi_page),
    n_fy_ic_only_subproject = sum(!fy_ic_only$is_parent),
    n_fy_ic_only_primary_mech = sum(fy_ic_only$primary_mech),
    n_month_only = nrow(month_only),
    n_month_only_primary_mech = sum(month_only$primary_mech),
    n_discordant_in_analytic_sample = sum(discordant_df$in_analytic_sample),
    n_discordant_in_other_cache = sum(discordant_df$in_other_cache),
    n_page_boundaries = sum(page_geometry_df$n_pages - 1L),
    pct_singlepage_comparable = 100 * mean(
        !dplyr::inner_join(
            month_cmp,
            dplyr::select(page_geometry_df, noa_month, award_type, multi_page),
            by = c("noa_month", "award_type")
        )$multi_page
    ),
    n_no_noa_comparable_types = sum(
        is.na(fy_ic_df$noa) &
            fy_ic_df$award_type %in% COMPARE_TYPES &
            fy_ic_df$fy %in% COMPARE_YEARS
    ),
    n_no_noa_primary_mech = sum(
        is.na(fy_ic_df$noa) & fy_ic_df$primary_mech
    ),
    n_cores_both_caches = sum(gap_years_df$in_both_caches),
    n_cores_hole_delta = sum(gap_years_df$delta != 0L, na.rm = TRUE)
)

## Save ----
arrow::write_parquet(
    summary_df,
    here::here("data", "verify_pull_summary.parquet")
)
arrow::write_parquet(
    discordant_df,
    here::here("data", "verify_pull_discordant.parquet")
)
arrow::write_parquet(
    page_geometry_df,
    here::here("data", "verify_page_geometry.parquet")
)
arrow::write_parquet(
    duplicates_df,
    here::here("data", "verify_duplicates.parquet")
)
arrow::write_parquet(
    gap_years_df,
    here::here("data", "verify_gap_years.parquet")
)
arrow::write_parquet(
    october_df,
    here::here("data", "verify_october.parquet")
)
