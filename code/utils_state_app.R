## utils_state_app.R ----

library(dplyr)
library(tibble)
library(purrr)

#' Table 1 (grant characteristics) for one geography, as display strings.
#'
#' Follows the Table 1 document: one row per grant among the geography's
#' continuation segments, column percentages, IC rows ordered by count.
#' Cells whose column has fewer than `min_n` grants print a count only, or
#' an em dash for summary statistics.
#'
#' @param geo_df Continuation segments for one geography.
#' @param min_n Smallest column size that prints percentages and summaries.
#' @returns List with the three column sizes and a tibble of rows.
build_table1 <- function(geo_df, min_n = 10L) {
    grant_level <- geo_df |>
        dplyr::mutate(
            is_flagged = fl_noidx_any,
            mechanism = dplyr::case_when(
                activity == "R01" ~ "R01",
                grepl("^R", activity) ~ "Other research R",
                grepl("^K", activity) ~ "Individual K",
                grepl("^DP", activity) ~ "DP"
            ),
            topic_group = dplyr::case_when(
                !is_flagged ~ NA_character_,
                label == "on_topic" ~ "On-topic",
                .default = "Not on-topic"
            )
        ) |>
        dplyr::group_by(core) |>
        dplyr::summarize(
            is_flagged = dplyr::first(is_flagged),
            topic_group = dplyr::first(topic_group),
            n_segments = dplyr::n(),
            annual_award = stats::median(amount, na.rm = TRUE),
            mechanism = mechanism[which.max(budget_year)],
            ic = as.character(ic[which.max(budget_year)]),
            has_post = any(budget_year >= 2025),
            .groups = "drop"
        )

    columns <- list(
        overall = grant_level,
        flagged = dplyr::filter(grant_level, is_flagged),
        unflagged = dplyr::filter(grant_level, !is_flagged)
    )

    format_count_percent <- function(count, denominator) {
        if (denominator < min_n) {
            return(format_count(count))
        }
        sprintf("%s (%.1f)", format_count(count), 100 * count / denominator)
    }

    summarize_mean_sd <- function(values) {
        if (length(values) < min_n) {
            return("—")
        }
        sprintf("%.1f (%.1f)", mean(values), stats::sd(values))
    }

    summarize_award_amount <- function(amounts) {
        if (length(amounts) < min_n) {
            return("—")
        }
        quartiles <- stats::quantile(
            amounts,
            c(0.25, 0.5, 0.75),
            na.rm = TRUE,
            names = FALSE
        )
        sprintf(
            "%s (%s-%s)",
            format_count(quartiles[2]),
            format_count(quartiles[1]),
            format_count(quartiles[3])
        )
    }

    count_row <- function(characteristic, values) {
        tibble::tibble(
            characteristic = characteristic,
            row_type = "level",
            overall = format_count_percent(
                sum(values(columns$overall)),
                nrow(columns$overall)
            ),
            flagged = format_count_percent(
                sum(values(columns$flagged)),
                nrow(columns$flagged)
            ),
            unflagged = format_count_percent(
                sum(values(columns$unflagged)),
                nrow(columns$unflagged)
            )
        )
    }

    categorical_block <- function(variable, levels, section_title) {
        dplyr::bind_rows(
            tibble::tibble(
                characteristic = section_title,
                row_type = "header",
                overall = "",
                flagged = "",
                unflagged = ""
            ),
            purrr::map(levels, \(level) {
                count_row(level, \(g) g[[variable]] %in% level) |>
                    dplyr::mutate(row_type = "indent")
            }) |>
                purrr::list_rbind()
        )
    }

    institute_order <- grant_level |>
        dplyr::count(ic, sort = TRUE) |>
        dplyr::pull(ic)

    topic_rows <- tibble::tibble(
        characteristic = c("On-topic", "Not on-topic"),
        row_type = "indent",
        overall = "—",
        flagged = purrr::map_chr(
            c("On-topic", "Not on-topic"),
            \(level) {
                format_count_percent(
                    sum(columns$flagged$topic_group %in% level),
                    nrow(columns$flagged)
                )
            }
        ),
        unflagged = "—"
    )

    rows <- dplyr::bind_rows(
        tibble::tibble(
            characteristic = "Continuation segments per grant, mean (SD)",
            row_type = "level",
            overall = summarize_mean_sd(columns$overall$n_segments),
            flagged = summarize_mean_sd(columns$flagged$n_segments),
            unflagged = summarize_mean_sd(columns$unflagged$n_segments)
        ),
        tibble::tibble(
            characteristic = "Annual award, $, median (IQR)",
            row_type = "level",
            overall = summarize_award_amount(columns$overall$annual_award),
            flagged = summarize_award_amount(columns$flagged$annual_award),
            unflagged = summarize_award_amount(columns$unflagged$annual_award)
        ),
        categorical_block(
            "mechanism",
            c("R01", "Other research R", "Individual K", "DP"),
            "Mechanism, No. (%)"
        ),
        categorical_block(
            "ic",
            institute_order,
            "NIH Institute/Center, No. (%)"
        ),
        count_row(
            "Continuation due January 2025 to June 2026, No. (%)",
            \(g) g$has_post
        ),
        tibble::tibble(
            characteristic = "Topic among flagged grants, No. (%)",
            row_type = "header",
            overall = "",
            flagged = "",
            unflagged = ""
        ),
        topic_rows
    )

    list(
        n_overall = nrow(columns$overall),
        n_flagged = nrow(columns$flagged),
        n_unflagged = nrow(columns$unflagged),
        rows = rows
    )
}