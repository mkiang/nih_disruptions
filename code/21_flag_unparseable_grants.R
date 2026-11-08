## 21_flag_unparseable_grants.R ----
##
## Flag {coder, grant} sets where a model keeps returning unparseable 
## responses while every reliable model coded the grant fine. 
## 
## WARNING: This is made to run cyclically with the file before it. So you need
## to run the LLM calls. Then run this to go through the calls and figure out
## which ones were unparseable and note them in our list. Then run the previous
## file again which will read in the list of unparsable grants and skip them.
## And repeat. You could skip this entire script and it'll be fine but you'll
## burn a bunch of tokens on an unparsable grant. 
## 
## Also note that we only had reliability issues with Opus and Sonnet and we
## did *NOT* have access to Fable, which we think probably would also trigger
## some biosecurity screens. You'll need to adjust the CONSTANTS to your 
## setup. 
##
## Input:  topic_validation/labels/llm_<coder>_r<NN>.csv
##         data_raw/llm_coding/<coder>/partial_r<NN>.csv
## Output: data/quarantine_unparseable.csv

## Imports ----
library(dplyr)
library(tidyr)
library(purrr)
library(readr)
library(here)
library(fs)

## Constants ----
VALID <- c("on_topic", "borderline", "not_on_topic")
CHOKE <- c("claude_opus", "claude_sonnet")
RELIABLE <- c("codex_gpt55", "codex_gpt54", "codex_gpt54mini", "claude_haiku")
CODERS <- c(CHOKE, RELIABLE)
REPS <- 1:10
UNPARSED_MIN <- 5L
LBL_DIR <- here::here("topic_validation", "labels")
RAW_DIR <- here::here("data_raw", "llm_coding")
QFILE <- here::here("data", "quarantine_unparseable.csv")

## Read one label source ----
read_labels <- function(path) {
    if (!fs::file_exists(path)) {
        return(NULL)
    }

    label_df <- readr::read_csv(
        path,
        col_types = readr::cols(.default = readr::col_character())
    )
    if (!all(c("row_id", "label") %in% names(label_df))) {
        return(NULL)
    }

    dplyr::transmute(
        label_df,
        row_id = as.character(row_id),
        label = as.character(label)
    )
}

## Per {coder, rep, grant} status ----
status_one <- function(coder, rep) {
    combined_labels <- dplyr::bind_rows(
        read_labels(
            fs::path(LBL_DIR, sprintf("llm_%s_r%02d.csv", coder, rep))
        ),
        read_labels(
            fs::path(RAW_DIR, coder, sprintf("partial_r%02d.csv", rep))
        )
    )
    if (!nrow(combined_labels)) {
        return(NULL)
    }

    combined_labels |>
        dplyr::group_by(row_id) |>
        dplyr::summarize(
            status = dplyr::case_when(
                any(label %in% VALID) ~ "valid",
                any(label == "unparsed") ~ "unparsed",
                TRUE ~ "other"
            ),
            .groups = "drop"
        ) |>
        dplyr::mutate(coder = coder, rep = rep)
}

status_df <- tidyr::expand_grid(coder = CODERS, rep = REPS) |>
    purrr::pmap(\(coder, rep) status_one(coder, rep)) |>
    purrr::compact() |>
    purrr::list_rbind()

## Tally ----
tally <- status_df |>
    dplyr::group_by(coder, row_id) |>
    dplyr::summarize(
        n_unparsed = sum(status == "unparsed"),
        n_valid = sum(status == "valid"),
        .groups = "drop"
    )

## Every reliable model coded the grant at least once ----
reliable_ok <- tally |>
    dplyr::filter(coder %in% RELIABLE, n_valid >= 1) |>
    dplyr::count(row_id) |>
    dplyr::filter(n == length(RELIABLE)) |>
    dplyr::pull(row_id)

## New flags ----
flagged <- tally |>
    dplyr::filter(
        coder %in% CHOKE,
        n_unparsed >= UNPARSED_MIN,
        row_id %in% reliable_ok
    ) |>
    dplyr::transmute(
        coder,
        row_id,
        n_unparsed,
        n_valid,
        reason = "chronic_unparseable"
    )

## Add to the existing list ----
prior <- if (fs::file_exists(QFILE)) {
    readr::read_csv(
        QFILE,
        col_types = readr::cols(
            coder = readr::col_character(),
            row_id = readr::col_character(),
            n_unparsed = readr::col_integer(),
            n_valid = readr::col_integer(),
            reason = readr::col_character()
        )
    )
} else {
    flagged[0, ]
}

out <- dplyr::bind_rows(prior, flagged) |>
    dplyr::group_by(coder, row_id) |>
    dplyr::summarize(
        n_unparsed = max(n_unparsed),
        n_valid = max(n_valid),
        reason = dplyr::first(reason),
        .groups = "drop"
    ) |>
    dplyr::arrange(coder, row_id)

## Save ----
fs::dir_create(fs::path_dir(QFILE))
readr::write_csv(out, QFILE)
