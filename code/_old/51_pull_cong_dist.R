## 51_pull_cong_dist.R ----
##
## Congressional district of the awardee institution for each analytic
## continuation segment, as reported by NIH RePORTER on the pull date.
##
## Inputs:
##    - data/org_geography.parquet
## Outputs:
##    - data_raw/reporter_congdist_20261216/congdist_<key>.rds

## Imports ----
library(arrow)
library(digest)
library(dplyr)
library(fs)
library(here)
library(httr2)
source(here::here("code", "utils.R"))

## Constants ----
OUT <- here::here("data_raw", "reporter_congdist_20261216")
BATCH_SIZE <- 500L
PAGE_SIZE <- 500L
PAGE_PAUSE <- 1.1
REQUEST_TIMEOUT <- 300
QUERY_FIELDS <- list("ApplId", "CongDist")

## Helper functions ----
batch_key <- function(appl_ids) {
    substr(digest::digest(sort(appl_ids), algo = "sha1"), 1, 12)
}

fetch_batch <- function(appl_ids) {
    records <- list()
    offset <- 0L

    repeat {
        request_body <- list(
            criteria = list(appl_ids = as.list(as.integer(appl_ids))),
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

        records <- c(records, parsed_body$results)
        offset <- offset + PAGE_SIZE

        if (offset >= total) {
            break
        }

        Sys.sleep(PAGE_PAUSE)
    }

    returned <- vapply(
        records,
        \(x) as.character(x[["appl_id"]] %||% NA_character_),
        character(1)
    )

    if (length(records) > 0L && !all(returned %in% appl_ids)) {
        stop("batch returned an application ID that was not requested")
    }

    records
}

## Data ----
analytic_ids <- arrow::read_parquet(
    here::here("data", "org_geography.parquet"),
    col_select = "appl_id"
) |>
    dplyr::arrange(as.integer(appl_id)) |>
    dplyr::pull(appl_id)

batches <- split(
    analytic_ids,
    ceiling(seq_along(analytic_ids) / BATCH_SIZE)
)

## Pull each batch ----
fs::dir_create(OUT)

for (batch_ids in batches) {
    batch_file <- here::here(
        OUT,
        sprintf("congdist_%s.rds", batch_key(batch_ids))
    )

    if (fs::file_exists(batch_file)) {
        next
    }

    batch_records <- fetch_batch(batch_ids)

    temp_file <- sprintf("%s.tmp", batch_file)
    saveRDS(batch_records, temp_file, compress = "gzip")
    fs::file_move(temp_file, batch_file)

    Sys.sleep(PAGE_PAUSE)
}