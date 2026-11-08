## 05_pull_alltype_segments.R ----
##
## Input:  data/segments.parquet
## Output: data_raw/reporter_alltype_full_20260827/alltype_<key>.rds

## Imports ----
library(arrow)
library(digest)
library(dplyr)
library(fs)
library(here)
library(httr2)
source(here::here("code", "utils.R"))

## Constants ----
OUT <- here::here("data_raw", "reporter_alltype_full_20260827")
BATCH_SIZE <- 50L
PAGE_SIZE <- 500L
PAGE_PAUSE <- 1.1
REQUEST_TIMEOUT <- 300
OFFSET_CAP <- 15000L
QUERY_FIELDS <- list(
    "ApplId",
    "CoreProjectNum",
    "ProjectNum",
    "AwardType",
    "ActivityCode",
    "FiscalYear",
    "BudgetStart",
    "BudgetEnd",
    "ProjectEndDate",
    "AwardNoticeDate",
    "SubprojectId"
)

## Helper functions ----

batch_key <- function(cores) {
    substr(digest::digest(sort(cores), algo = "sha1"), 1, 12)
}

fetch_batch <- function(cores) {
    records <- list()
    offset <- 0L

    repeat {
        request_body <- list(
            criteria = list(project_nums = as.list(cores)),
            include_fields = QUERY_FIELDS,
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
        total <- as.integer(parsed_body$meta$total)

        if (total == 0L) {
            break
        }

        if (total >= OFFSET_CAP) {
            stop("batch exceeds the offset cap; reduce BATCH_SIZE")
        }

        records <- c(records, parsed_body$results)
        offset <- offset + PAGE_SIZE

        if (offset >= total) {
            break
        }

        Sys.sleep(PAGE_PAUSE)
    }

    returned <- vapply(
        records,
        \(x) as.character(x[["core_project_num"]] %||% NA_character_),
        character(1)
    )

    if (length(records) > 0L && !all(returned %in% cores)) {
        stop("batch returned a core project number that was not requested")
    }

    records
}

## Data ----
cohort_cores <- arrow::read_parquet(here::here("data", "segments.parquet")) |>
    dplyr::filter(!intramural, is_primary_mech(activity)) |>
    dplyr::group_by(core) |>
    dplyr::filter(any(fy <= 2024)) |>
    dplyr::ungroup() |>
    dplyr::distinct(core) |>
    dplyr::arrange(core) |>
    dplyr::pull(core)

batches <- split(
    cohort_cores,
    ceiling(seq_along(cohort_cores) / BATCH_SIZE)
)

## Pull each batch ----
fs::dir_create(OUT)

for (batch_cores in batches) {
    batch_file <- fs::path(
        OUT,
        sprintf("alltype_%s.rds", batch_key(batch_cores))
    )

    if (fs::file_exists(batch_file)) {
        next
    }

    batch_records <- fetch_batch(batch_cores)

    temp_file <- sprintf("%s.tmp", batch_file)
    saveRDS(batch_records, temp_file, compress = "gzip")
    fs::file_move(temp_file, batch_file)

    Sys.sleep(PAGE_PAUSE)
}
