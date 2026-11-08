## 90_pull_reporter_by_fy_ic.R ----
##
## A verification cache of the RePORTER record set, sharded by fiscal year,
## administering IC, and subproject status. Fiscal year is a record attribute
## rather than a date range, so this grid reaches records the notice-month
## cache cannot.
##
## Input:
## Output: data_raw/reporter_text_verify_20260826/
##             reporter_fy_ic_YYYY_IC_{parent,subproject}.rds

## Imports ----
library(fs)
library(here)
library(httr2)
source(here::here("code", "utils.R"))

## Constants ----
OUT <- here::here("data_raw", "reporter_text_verify_20260826")
FISCAL_YEARS <- 2012:2026
PAGE_SIZE <- 500L
PAGE_PAUSE <- 1.1
REQUEST_TIMEOUT <- 300
OFFSET_CAP <- 15000L

## Infrastructure ----
fs::dir_create(OUT)
SLICE_PARTS <- list(
    parent = list(exclude_subprojects = TRUE),
    subproject = list(sub_project_only = TRUE)
)

## Helper functions ----

## Fetch one (fiscal year x IC) slice, paging until exhausted.
fetch_slice <- function(fiscal_year, ic, part) {
    records <- list()
    offset <- 0L

    repeat {
        request_body <- list(
            criteria = c(
                list(
                    agencies = list(ic),
                    is_agency_admin = TRUE,
                    is_agency_funding = FALSE,
                    fiscal_years = list(fiscal_year)
                ),
                SLICE_PARTS[[part]]
            ),
            include_fields = REPORTER_INCLUDE,
            limit = PAGE_SIZE,
            offset = offset,
            sort_field = "appl_id",
            sort_order = "asc"
        )

        response <- httr2::request(REPORTER_API) |>
            httr2::req_user_agent(REPORTER_UA) |>
            httr2::req_headers(`Content-Type` = "application/json") |>
            httr2::req_timeout(REQUEST_TIMEOUT) |>
            httr2::req_body_json(request_body) |>
            httr2::req_retry(max_tries = 4, backoff = ~3) |>
            httr2::req_perform()

        parsed_body <- httr2::resp_body_json(response, simplifyVector = FALSE)

        ## Deterministic paging is the premise of this cache. A mid-run
        ## fallback to relevance order would silently void it.
        if (!identical(parsed_body$meta$sort_field, "appl_id")) {
            stop("sort_field was not honored")
        }

        total <- as.integer(parsed_body$meta$total)

        if (total >= OFFSET_CAP) {
            stop(sprintf("total=%d reaches the offset cap", total))
        }

        if (total == 0L) {
            break
        }

        records <- c(records, parsed_body$results)
        offset <- offset + PAGE_SIZE

        if (offset >= total) {
            break
        }

        Sys.sleep(PAGE_PAUSE)
    }

    appl_ids <- vapply(
        records,
        \(x) as.character(x[["appl_id"]] %||% NA_character_),
        character(1)
    )

    ## The record count alone passes when a duplicated row offsets a skipped
    ## one, which is the failure this cache exists to measure.
    if (length(records) != total || length(unique(appl_ids)) != total) {
        stop(sprintf(
            "returned %d records (%d distinct) against a total of %d",
            length(records),
            length(unique(appl_ids)),
            total
        ))
    }

    ## An ignored `agencies` criterion would otherwise cache 390 plausible
    ## slices of the wrong records.
    if (total > 0L) {
        admin <- records[[1]]$agency_ic_admin$abbreviation %||% NA_character_

        if (!identical(admin, ic)) {
            stop(sprintf("slice is administered by %s", admin))
        }
    }

    records
}

## Pull each slice ----
for (fiscal_year in FISCAL_YEARS) {
    for (ic in REPORTER_ICS) {
        for (part in names(SLICE_PARTS)) {
            slice_file <- here::here(
                OUT,
                sprintf("reporter_fy_ic_%d_%s_%s.rds", fiscal_year, ic, part)
            )

            if (fs::file_exists(slice_file)) {
                next
            }

            slice_records <- fetch_slice(fiscal_year, ic, part)

            ## gzip rather than xz: 32 s to 2 s on the largest slice.
            saveRDS(slice_records, slice_file, compress = "gzip")

            Sys.sleep(PAGE_PAUSE)
        }
    }
}
