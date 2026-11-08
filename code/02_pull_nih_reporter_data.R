## 02_pull_nih_reporter_data.R ----
##
## Pull records from the NIH RePORTER API v2, one (award-notice month x
## award type) slice at a time, caching each to disk.
##
## Input: 
## Output: data_raw/reporter_text/reporter_text_YYYYMM_typeN.rds

## Imports ----
library(httr2)
library(fs)
library(here)

## Constants ----
UA <- "nih-disruption/1.0"
API <- "https://api.reporter.nih.gov/v2/projects/search"
OUT <- here::here("data_raw", "reporter_text")
AWARD_TYPES <- c("1", "2", "5")
MONTHS <- seq(as.Date("2011-10-01"), as.Date("2026-08-01"), by = "month")
LAST_MONTH <- max(MONTHS)
INCLUDE <- list(
    "ApplId",
    "CoreProjectNum",
    "FiscalYear",
    "AwardType",
    "ActivityCode",
    "AgencyIcAdmin",
    "ProjectStartDate",
    "ProjectEndDate",
    "BudgetStart",
    "BudgetEnd",
    "AwardNoticeDate",
    "AwardAmount",
    "DirectCostAmt",
    "ProjectTitle",
    "AbstractText",
    "PhrText",
    "Terms",
    "PrefTerms",
    "SpendingCategoriesDesc",
    "FullStudySection",
    "ProgramOfficers",
    "Organization",
    "PrincipalInvestigators",
    "OpportunityNumber",
    "ProjectNumSplit",
    "SubprojectId"
)

## Infrastructure ----
fs::dir_create(OUT)

## Helper functions ----

## Fetch one (month x award type) slice, paging until exhausted.
fetch_slice <- function(month_start, month_end, type) {
    all_results <- list()
    offset <- 0L

    repeat {
        request_body <- list(
            criteria = list(
                agencies = list("NIH"),
                award_types = list(type),
                award_notice_date = list(
                    from_date = format(month_start),
                    to_date = format(month_end)
                )
            ),
            include_fields = INCLUDE,
            limit = 500L,
            offset = offset
        )

        response <- httr2::request(API) |>
            httr2::req_user_agent(UA) |>
            httr2::req_headers(`Content-Type` = "application/json") |>
            httr2::req_body_json(request_body) |>
            httr2::req_retry(max_tries = 4, backoff = ~3) |>
            httr2::req_perform()

        parsed_body <- httr2::resp_body_json(response, simplifyVector = FALSE)

        total <- parsed_body$meta$total

        if (is.null(total)) {
            total <- 0L
        }

        if (total == 0L) {
            break
        }

        if (total >= 15000L) {
            stop(sprintf("total=%d exceeds offset cap", total))
        }

        all_results <- c(all_results, parsed_body$results)

        offset <- offset + 500L

        if (offset >= total) {
            break
        }

        Sys.sleep(1.1)
    }
    all_results
}

## Pull each slice ----
for (month_start in MONTHS) {
    month_start <- as.Date(month_start, origin = "1970-01-01")
    month_end <- seq(month_start, by = "month", length.out = 2)[2] - 1

    ## Always pull the last month just in case there is some backfill
    force_pull <- month_start == LAST_MONTH

    for (type in AWARD_TYPES) {
        slice_file <- here::here(
            OUT,
            sprintf(
                "reporter_text_%s_type%s.rds",
                format(month_start, "%Y%m"),
                type
            )
        )

        if (fs::file_exists(slice_file) && !force_pull) {
            next
        }

        slice_records <- fetch_slice(month_start, month_end, type)

        saveRDS(slice_records, slice_file, compress = "xz")
    }
}
