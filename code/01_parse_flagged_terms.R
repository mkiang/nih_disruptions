## 01_parse_flagged_terms.R ----
##
## Parse the "disfavored" words from the Nature-published term list PDF 
## into a tidy CSV of (term, category). See data_raw/README.md.
##
## Input:  data_raw/flagged_terms/52836226.pdf
## Output: data/flagged_terms_2025.csv

## Imports ----
library(pdftools)
library(stringr)
library(dplyr)
library(tibble)
library(readr)
library(here)

## Constants ----
## Category labels exactly as they appear in the source PDF. Note the PDF
## misspells the vaccine category as "Vaccine Heistancy" (corrected below).
PDF <- here::here("data_raw", "flagged_terms", "52836226.pdf")
OUT_CSV <- here::here("data", "flagged_terms_2025.csv")
CATEGORIES <- c(
    "Climate Change",
    "DEI",
    "Gender",
    "Misinformation",
    "Vaccine Heistancy"
)

## Parse the two-column table ----
pdf_lines <- pdftools::pdf_text(PDF) |>
    stringr::str_split("\n") |>
    unlist() |>
    stringr::str_trim()

term_category_parts <- stringr::str_split_fixed(pdf_lines, "\\s{2,}", 2)

terms_df <- tibble::tibble(
    term = stringr::str_squish(term_category_parts[, 1]),
    category = stringr::str_squish(term_category_parts[, 2])
) |>
    dplyr::filter(category %in% CATEGORIES, term != "") |>
    # correct the source PDF's misspelling of the vaccine category
    dplyr::mutate(
        category = dplyr::if_else(
            category == "Vaccine Heistancy",
            "Vaccine Hesitancy",
            category
        )
    ) |>
    dplyr::distinct(term, category) |>
    dplyr::arrange(category, term)

## Save ----
readr::write_csv(terms_df, OUT_CSV)
