## utils.R ----
## 
## AI Use: Opus 4.8 was used to extensively document the code in this file, 
## including making sure my roxygen documentation was correct and up to date.
## It was also used for consolidating helper functions from other scripts
## into this one, simplifying some of my own functions when possible, and
## other code hygeine tasks.

library(binom)
library(dplyr)
library(ggplot2)
library(ggsci)
library(here)
library(jsonlite)
library(purrr)
library(ragg)
library(stringi)
library(stringr)
library(tibble)

## Constants (figure palette + theme) ----
## Evaluated at source() time.
jama <- ggsci::pal_jama("default")(7)

## Semantic color convention -- one hue per meaning, applied across every
## figure. Never reuse an exposure/topic hue for a different purpose.
##   Exposure contrast (primary): unflagged = slate baseline, flagged = red.
##   Topic decomposition of the flagged group: off = green, on = purple.
## Free hues left for other roles: orange (jama[2]), blue (jama[3]),
## grey (jama[7]). Ordered lateness thresholds use a sequential blue ramp
## keyed off jama[3], not the categorical exposure hues.
col_unflagged <- jama[1]
col_flagged <- jama[4]
col_offtopic <- jama[5]
col_ontopic <- jama[6]
border <- ggplot2::theme(
    panel.border = ggplot2::element_rect(
        color = "grey80",
        fill = NA,
        linewidth = 0.4
    )
)
legbox <- ggplot2::element_rect(
    fill = "white",
    color = "grey70",
    linewidth = 0.3
)

## Enlarged type for supplement figures. On a portrait 8.5x11 page a supplement
## figure is shrunk to the ~6.5in text column (~0.66x), which renders the base
## 10-12pt sizes too small; these bump the printed type into a ~9-11pt range.
## Add after the base theme in a supplement figure; main figures keep the base
## sizes.
efig_text <- ggplot2::theme(
    axis.text = ggplot2::element_text(size = 14),
    axis.title.x = ggplot2::element_text(size = 16),
    axis.title.y = ggplot2::element_text(size = 16),
    legend.text = ggplot2::element_text(size = 14),
    legend.title = ggplot2::element_text(size = 14),
    strip.text = ggplot2::element_text(size = 14)
)

## RePORTER API constants ----
## Held here so that pulls sharded on different axes request an identical
## field set. Two caches built from different `include_fields` are not
## comparable, and nothing errors to say so.

## RePORTER v2 project-search endpoint.
REPORTER_API <- "https://api.reporter.nih.gov/v2/projects/search"

## Generic user agent. Never append an email, name, or affiliation.
REPORTER_UA <- "nih-disruption/1.0"

## NIH ICs that make extramural awards, including NCRR (dissolved 2011) and
## OD, excluding CSR/CIT/CC. `criteria.agencies` takes these abbreviations.
## The nested `agency_ic_admin.code` form is silently ignored by the API.
REPORTER_ICS <- c(
    "FIC",
    "NCATS",
    "NCCIH",
    "NCI",
    "NCRR",
    "NEI",
    "NHGRI",
    "NHLBI",
    "NIA",
    "NIAAA",
    "NIAID",
    "NIAMS",
    "NIBIB",
    "NICHD",
    "NIDA",
    "NIDCD",
    "NIDCR",
    "NIDDK",
    "NIEHS",
    "NIGMS",
    "NIMH",
    "NIMHD",
    "NINDS",
    "NINR",
    "NLM",
    "OD"
)

## Record fields requested from every pull.
REPORTER_INCLUDE <- list(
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

## Helper functions ----

#' Is an activity code an individual-investigator (single-project) mechanism?
#'
#' The primary analytic population: R-research
#' (R01/03/21/33/34/35/37/15/16/56/61, R00, RF1, RL1), individual K (all K
#' except K12/KL2), and DP. Excludes centers (P/U), training/fellowships,
#' K12/KL2, SBIR/STTR, U01, G/S.
#'
#' @param activity Character vector of NIH activity codes (e.g. "R01",
#'   "K99", "P30").
#' @returns Logical vector, TRUE where the code is a primary single-project
#'   mechanism.
is_primary_mech <- function(activity) {
    r <- grepl("^R(01|03|21|33|34|35|37|15|16|56|61)$", activity) |
        activity %in% c("R00", "RF1", "RL1")
    k <- grepl("^K", activity) & !activity %in% c("K12", "KL2")
    grepl("^DP", activity) | r | k
}

#' Screened-category codes to display labels. The single source for the
#' category set and its labels -- add or relabel categories here. Names are
#' the de-spaced codes, values the display labels.
#'
#' @returns A named character vector (code -> label).
return_category_labels <- function() {
    c(
        DEI = "DEI",
        Gender = "Gender",
        ClimateChange = "Climate Change",
        VaccineHesitancy = "Vaccine Hesitancy",
        Misinformation = "Misinformation"
    )
}

#' Topic exposure group for the topic DiD: unflagged / off / on.
#'
#' `unflagged` = not flagged (the reference, label ignored). Among flagged,
#' `on` = on_topic and `off` = off-topic, with borderline routed by
#' `borderline` ("off" folds it into off [the binary-primary collapse],
#' "on" into on, "drop" sets it NA). A flagged core whose label is missing
#' or not one of the three valid values is NA. Callers drop NA with
#' filter(!is.na(.)).
#'
#' @param flagged Logical vector, TRUE where the core carries flagged
#'   vocabulary.
#' @param label Character vector of topic labels
#'   (on_topic/borderline/not_on_topic).
#' @param borderline How to route borderline: "off" (default), "on", or
#'   "drop".
#' @returns Factor with levels c("unflagged", "off", "on") (reference first).
categorize_topic <- function(
    flagged,
    label,
    borderline = c("off", "on", "drop")
) {
    borderline <- match.arg(borderline)
    on_lab <- if (borderline == "on") {
        c("on_topic", "borderline")
    } else {
        "on_topic"
    }
    off_lab <- if (borderline == "off") {
        c("not_on_topic", "borderline")
    } else {
        "not_on_topic"
    }
    grp <- dplyr::case_when(
        !flagged ~ "unflagged",
        flagged & label %in% on_lab ~ "on",
        flagged & label %in% off_lab ~ "off",
        TRUE ~ NA_character_
    )
    factor(grp, levels = c("unflagged", "off", "on"))
}

#' Wilson score interval for a binomial proportion, on the 0-100
#' (percentage) scale.
#'
#' Thin adapter over the vetted `binom::binom.confint(method = "wilson")` --
#' do NOT hand-roll the interval math. Handles only the empty case and the
#' return shape/scaling: a NAMED length-3 vector so consumers can index by
#' name. A 2-value reader takes `["lower"]`/`["upper"]`, and a consumer on the
#' 0-1 scale divides by 100. Names follow the project convention
#' (`lower`/`upper`, never `lo`/`hi`). binom uses the exact qnorm(0.975), not
#' 1.96.
#'
#' @param k Numeric count of successes.
#' @param n Numeric count of trials.
#' @param conf_level Confidence level (default 0.95).
#' @returns Named numeric c(p, lower, upper) as percentages. All NA when
#'   n == 0.
calculate_wilson <- function(k, n, conf_level = 0.95) {
    if (n == 0) {
        return(c(p = NA_real_, lower = NA_real_, upper = NA_real_))
    }
    ci <- binom::binom.confint(
        k,
        n,
        conf.level = conf_level,
        methods = "wilson"
    )
    c(p = 100 * ci$mean, lower = 100 * ci$lower, upper = 100 * ci$upper)
}

#' Save a ggplot as a publication figure: vector PDF + high-resolution JPG.
#'
#' PDF via quartz(type = "pdf") in an aqua session (embeds Arial Narrow) or
#' cairo_pdf headless -- plus a systemfonts-correct JPG at >=600 dpi (Kiang
#' Lab figure standard). Pass explicit w/h at each call to preserve that
#' figure's intended dimensions.
#'
#' @param name File stem written under plots/ (no extension).
#' @param p A ggplot object.
#' @param w,h Width and height in inches.
#' @returns Invisibly NULL. Writes plots/<name>.pdf and plots/<name>.jpg.
save_fig <- function(name, p, w = 11, h = 4.7, scale = 1) {
    if (capabilities("aqua")) {
        ggplot2::ggsave(
            here::here("plots", paste0(name, ".pdf")),
            p,
            width = w,
            height = h,
            scale = scale,
            device = grDevices::quartz,
            type = "pdf",
            bg = "white"
        )
    } else {
        ggplot2::ggsave(
            here::here("plots", paste0(name, ".pdf")),
            p,
            width = w,
            height = h,
            scale = scale,
            device = grDevices::cairo_pdf,
            bg = "white"
        )
    }
    ggplot2::ggsave(
        here::here("plots", paste0(name, ".jpg")),
        p,
        width = w,
        height = h,
        scale = scale,
        dpi = 600,
        device = ragg::agg_jpeg,
        quality = 100,
        bg = "white"
    )
}

#' Shrink a fitted fixest model for on-disk caching. Drops (a) the fitting-env
#' references `call_env`/`summary_flags` (each serializes a full copy of the
#' estimation data) and (b) the per-observation slots `scores`/`fixef_id`/
#' `residuals`/... -- the N x K `scores` matrix alone balloons an event-study
#' model (K ~ 50) to tens of MB. Keeps coef / vcov (the stored `cov.scaled`) /
#' confint / wald, so downstream code extracts cleanly from the reloaded
#' model. Use before saveRDS.
slim_fixest <- function(m) {
    m$call_env <- emptyenv()
    m$summary_flags <- NULL
    for (s in c(
        "scores",
        "fixef_id",
        "residuals",
        "fitted.values",
        "sumFE",
        "working_residuals",
        "irls_weights",
        "obs_selection"
    )) {
        m[[s]] <- NULL
    }
    m
}

#' The set of model specifications shared across the analysis, so the
#' definition lives in ONE place. Returns three s01-s16 keyed vectors: `fe`
#' (the fixest fixed-effect string), `covar` (an extra regressor -- only s12,
#' the continuous support-year maturity control), and `label` (the display
#' label). s09 is the primary (IC x year + quarter + activity). s13-s16 add
#' the coauthor-requested fixed-effect variants (calendar year-quarter,
#' activity-by-year, grant fixed effects); `yq` (calendar year-quarter) must
#' exist in the fitting data for s13-s15. Grant fixed effects (s16) are
#' identified only from grants observed both before and during/after 2025.
return_model_specs <- function() {
    list(
        fe = c(
            s01 = "yr",
            s02 = "yr + qoy",
            s03 = "yr + activity",
            s04 = "yr + ic",
            s05 = "yr + qoy + activity",
            s06 = "yr + qoy + ic",
            s07 = "yr + activity + ic",
            s08 = "yr + qoy + activity + ic",
            s09 = "ic^yr + qoy + activity",
            s10 = "prog_off^yr + qoy + activity",
            s11 = "ic^yr + prog_off + qoy + activity",
            s12 = "ic^yr + qoy + activity",
            s13 = "ic^yr + yq + activity",
            s14 = "ic + yq + activity",
            s15 = "ic^yr + activity^yr + yq",
            s16 = "core + ic^yr + qoy + activity"
        ),
        covar = c(
            s01 = "",
            s02 = "",
            s03 = "",
            s04 = "",
            s05 = "",
            s06 = "",
            s07 = "",
            s08 = "",
            s09 = "",
            s10 = "",
            s11 = "",
            s12 = "supp_year",
            s13 = "",
            s14 = "",
            s15 = "",
            s16 = ""
        ),
        label = c(
            s01 = "M1: Year",
            s02 = "M2: Year + Quarter",
            s03 = "M3: Year + Activity",
            s04 = "M4: Year + IC",
            s05 = "M5: Year + Quarter + Activity",
            s06 = "M6: Year + Quarter + IC",
            s07 = "M7: Year + Activity + IC",
            s08 = "M8: Year + Quarter + Activity + IC",
            s09 = "M9 (primary): IC × Year + Quarter + Activity",
            s10 = "M10: Program official × Year + Quarter + Activity",
            s11 = "M11: IC × Year + Program official + Quarter + Activity",
            s12 = "M12: IC × Year + Quarter + Activity + Grant age",
            s13 = "M13: IC × Year + Calendar year-quarter + Activity",
            s14 = "M14: IC + Calendar year-quarter + Activity",
            s15 = "M15: IC × Year + Activity × Year + Calendar year-quarter",
            s16 = "M16: IC × Year + Quarter + Activity + Grant"
        )
    )
}

## Exhibit registry ----
## Supplemental exhibits are numbered by order of first citation in the main
## text, which the journal requires. Every label in the manuscript, the
## supplement, and the table documents is built from these citekeys, so a
## change in citation order is a change to one of these two vectors.

EXHIBIT_FIGURES <- c(
    "consort",
    "llm_agreement",
    "event_studies",
    "n_over_time",
    "threshold_delay",
    "spec_forest",
    "sensitivity_forest",
    "topic_spec_forest",
    "topic_sensitivity_forest",
    "permutation",
    "ic_contrast",
    "never_issued"
)

EXHIBIT_TABLES <- c(
    "flagged_terms",
    "classifier_validation",
    "confusion",
    "gap_distribution",
    "late_issuance",
    "late_issuance_quarterly",
    "spec_ladder",
    "sensitivity",
    "ic_variation"
)

#' Build a supplemental-exhibit label from one or more citekeys. A contiguous
#' run collapses to a range ("eFigures 6-10"); anything else is listed. An
#' unknown citekey is an error rather than a silently missing number.
#' @param singular Label for one exhibit (e.g. "eFigure").
#' @param plural Label for several (e.g. "eFigures").
#' @param citekeys Character vector of citekeys.
#' @param registry Character vector giving the numbering order.
#' @returns Length-one character vector.
return_exhibit_label <- function(singular, plural, citekeys, registry) {
    idx <- match(citekeys, registry)
    if (anyNA(idx)) {
        stop(sprintf(
            "Unknown exhibit citekey: %s",
            paste(citekeys[is.na(idx)], collapse = ", ")
        ))
    }
    idx <- sort(unique(idx))
    if (length(idx) == 1) {
        return(sprintf("%s %d", singular, idx))
    }
    if (identical(idx, seq(min(idx), max(idx)))) {
        return(sprintf("%s %d-%d", plural, min(idx), max(idx)))
    }
    last <- idx[length(idx)]
    rest <- idx[-length(idx)]
    joined <- if (length(idx) == 2) {
        sprintf("%d and %d", rest, last)
    } else {
        sprintf("%s, and %d", paste(rest, collapse = ", "), last)
    }
    sprintf("%s %s", plural, joined)
}

#' Label one or more eFigures by citekey.
#' @param ... Citekeys from EXHIBIT_FIGURES.
#' @returns Length-one character vector (e.g. "eFigure 1", "eFigures 6-10").
return_efigure <- function(...) {
    return_exhibit_label("eFigure", "eFigures", c(...), EXHIBIT_FIGURES)
}

#' Label one or more eTables by citekey.
#' @param ... Citekeys from EXHIBIT_TABLES.
#' @returns Length-one character vector (e.g. "eTable 4", "eTables 2-3").
return_etable <- function(...) {
    return_exhibit_label("eTable", "eTables", c(...), EXHIBIT_TABLES)
}

## Display formatters ----
## Pure string formatters shared across the tables and manuscript. Each has an
## optional `na` slot so a call site can print an em dash for missing cells.
## Estimate formatters that close over a file-local critical value stay where
## they are used.

#' Format a count with thousands separators (e.g. 32610 -> "32,610"). Uses the
#' "d" integer format, which truncates any fractional part toward zero -- do
#' NOT round, or a non-integer input (e.g. an award-amount quantile) shifts by
#' a dollar.
#' @param value Numeric count vector.
#' @param na Optional replacement string for NA inputs (default keeps "NA").
#' @returns Character vector.
format_count <- function(value, na = NULL) {
    out <- formatC(value, format = "d", big.mark = ",")
    if (!is.null(na)) {
        out[is.na(value)] <- na
    }
    out
}

#' Format a percentage on the 0-100 scale with a trailing percent sign.
#' @param value Numeric vector already on the 0-100 scale.
#' @param digits Decimal places (default 1).
#' @param na Optional replacement string for NA inputs (default keeps "NA").
#' @returns Character vector.
format_percent <- function(value, digits = 1, na = NULL) {
    out <- sprintf(paste0("%.", digits, "f%%"), value)
    if (!is.null(na)) {
        out[is.na(value)] <- na
    }
    out
}

#' Format a number to two decimal places, printing an em dash for NA.
#' @param value Numeric vector.
#' @param na Replacement string for NA inputs (default em dash).
#' @returns Character vector.
format_2dp <- function(value, na = "—") {
    out <- sprintf("%.2f", value)
    out[is.na(value)] <- na
    out
}

#' Format a number to three decimal places.
#' @param value Numeric vector.
#' @returns Character vector.
format_3dp <- function(value) {
    sprintf("%.3f", value)
}

#' Format a small percentage, flooring anything below `threshold` to
#' "<threshold%" (e.g. 0.04 -> "<0.1%").
#' @param value Numeric scalar on the 0-100 scale.
#' @param threshold Floor below which the value is printed as "<threshold%".
#' @returns Character scalar.
format_percent_floor <- function(value, threshold = 0.1) {
    if (value < threshold) {
        paste0("<", format_percent(threshold, digits = 1))
    } else {
        format_percent(value, digits = 1)
    }
}

#' Format a median with its interquartile bounds: "m (lo, hi)".
#' @param median,lower,upper Numeric vectors (rounded to whole numbers).
#' @param na Optional replacement string when the median is NA.
#' @returns Character vector.
format_iqr <- function(median, lower, upper, na = NULL) {
    out <- sprintf("%.0f (%.0f, %.0f)", median, lower, upper)
    if (!is.null(na)) {
        out[is.na(median)] <- na
    }
    out
}

#' Format a mean with its standard deviation: "m (sd)".
#' @param mean,sd Numeric vectors.
#' @param na Optional replacement string when the mean is NA.
#' @returns Character vector.
format_mean_sd <- function(mean, sd, na = NULL) {
    out <- sprintf("%.1f (%.1f)", mean, sd)
    if (!is.null(na)) {
        out[is.na(mean)] <- na
    }
    out
}

#' Spell out a whole number 0-10 as an English word, otherwise fall back to a
#' comma-grouped count (e.g. 3 -> "three", 1400 -> "1,400").
#' @param value Numeric scalar.
#' @returns Character scalar.
spell_count <- function(value) {
    words <- c(
        "zero", "one", "two", "three", "four", "five",
        "six", "seven", "eight", "nine", "ten"
    )
    if (!is.na(value) && value == round(value) && value >= 0 && value <= 10) {
        words[value + 1]
    } else {
        format_count(value)
    }
}

## Text-matching helpers (keyword screen) ----
## Build the fixed-string search table, then match one normalized text
## against it.

#' Normalize text for fixed-string term matching: lowercase, strip
#' punctuation, pad with spaces.
#' @param x Character vector.
#' @returns Character vector, space-padded and squished.
normalize_text <- function(x) {
    x <- ifelse(is.na(x), "", x)
    ## Coerce to valid UTF-8 and lowercase with stringi -- base tolower()
    ## errors on some real abstracts (ligatures, stray 8-bit bytes) and
    ## killed parallel workers. Everything outside [a-z0-9 ] is stripped
    ## next, so this is byte-identical to the old tolower() path for valid
    ## text.
    x <- stringi::stri_enc_toutf8(x, is_unknown_8bit = TRUE, validate = TRUE)
    x <- stringi::stri_trans_tolower(x)
    x <- stringr::str_replace_all(x, "[^a-z0-9 ]+", " ")
    paste0(" ", stringr::str_squish(x), " ")
}

#' Build the fixed-string search table from the flagged-terms data frame.
#' Each term is space-padded (acronyms are lowercased and padded on both
#' sides so they match as whole words) for fixed-string detection against
#' normalize_text() output.
#' @param terms Data frame with columns `term` and `category`.
#' @returns `terms` with an added `s` column of space-padded search strings.
build_search_terms <- function(terms) {
    terms |>
        dplyr::mutate(
            acronym = !stringr::str_detect(term, " ") &
                term == stringr::str_to_upper(term) &
                stringr::str_detect(term, "[A-Z]"),
            s = dplyr::if_else(
                acronym,
                paste0(" ", stringr::str_to_lower(term), " "),
                paste0(" ", stringr::str_to_lower(term))
            )
        )
}

#' Match flagged terms in one normalized text against a search table.
#' @param ptxt Character scalar, one normalized document.
#' @param srch Search table from build_search_terms().
#' @param cats Category codes; their order sets the primary-category
#'   tie-break (first wins).
#' @returns List with matched `terms` (string), unique `cats`, the `primary`
#'   category, and the distinct-term count `n`.
match_terms <- function(ptxt, srch, cats = names(return_category_labels())) {
    hit <- stringr::str_detect(ptxt, stringr::fixed(srch$s))
    if (!any(hit)) {
        return(list(
            terms = "",
            cats = character(0),
            primary = NA_character_,
            n = 0L
        ))
    }
    hcat <- stringr::str_remove_all(srch$category[hit], " ")
    ncat <- table(factor(hcat, levels = cats))
    prim <- cats[which(ncat == max(ncat))][1]
    list(
        terms = paste(sort(unique(srch$term[hit])), collapse = "; "),
        cats = sort(unique(hcat)),
        primary = prim,
        n = dplyr::n_distinct(srch$term[hit])
    )
}

#' Strip Markdown code fences from an LLM response string.
#' @param s Character scalar.
#' @returns The de-fenced, trimmed string.
strip_fences <- function(s) {
    s <- sub("^\\s*```[a-zA-Z]*\\s*", "", s)
    trimws(sub("\\s*```\\s*$", "", s))
}

## LLM classifier core ----
## The validated prompt strings + pure parse/guard helpers shared by the
## reliability panel and the deployed classifier. Centralizing the SAME
## strings here removes the verbatim-copy drift hazard on the paper's main
## estimand.

#' System prompt for the topic classifier. VALIDATED -- do not edit without
#' re-validating; a run manifest pins this exact string by hash (`sys_hash`).
CLASSIFY_SYS <- paste(
    "You are an expert biomedical grant reviewer coding NIH grants for a measurement-validation study.",
    "Output ONLY a single JSON object {\"labels\":[{\"row_id\",\"label\",\"rationale\"}...]} and nothing else.",
    "No markdown, no code fences, no prose. One entry per grant, echoing the given row_id."
)

#' Classification rubric. VALIDATED -- a run manifest pins it by hash
#' (`rubric_hash`).
CLASSIFY_RUBRIC <- paste(
    "Decide whether each grant is SUBSTANTIVELY about the screened topic its matched category represents.",
    "on_topic: a central aim IS the disfavored area (health equity/disparities as a primary aim;",
    "  LGBTQ+/sexual-and-gender-minority health; DEI or pipeline-diversity training; climate-and-health;",
    "  vaccine hesitancy/uptake; health misinformation).",
    "borderline: the term is topically real but peripheral or standard usage (sex/gender as a covariate",
    "  or biological variable; cohort 'diversity'; 'minority' as a demographic control; one recruitment",
    "  criterion among many).",
    "not_on_topic: spurious substring or unrelated sense (transgene, statistical 'bias', gene 'expression').",
    "When torn, choose the LOWER (more conservative) label. Rationale <= 12 words.",
    sep = "\n"
)

#' Build the classifier user prompt: rubric + JSON-serialized grant rows.
#' @param rows Data frame of grants (row_id + outcome-blind view fields).
#' @param rubric Classification rubric string.
#' @returns Character scalar prompt.
build_classify_prompt <- function(rows, rubric = CLASSIFY_RUBRIC) {
    paste0(
        rubric,
        "\n\nGrants (JSON):\n",
        jsonlite::toJSON(
            rows,
            dataframe = "rows",
            auto_unbox = TRUE,
            na = "string"
        )
    )
}

#' Parse an LLM response into a labels tibble, or NULL on failure.
#' @param txt Raw model text (NULL / fenced JSON / bare array all handled).
#' @param allow_ids Character vector of permitted row_ids (others dropped).
#' @param valid Character vector of permitted labels (others dropped).
#' @returns Tibble(row_id, label, rationale), distinct by row_id, or NULL.
parse_labels <- function(txt, allow_ids, valid) {
    if (is.null(txt) || !nzchar(trimws(txt))) {
        return(NULL)
    }
    obj <- tryCatch(
        jsonlite::fromJSON(strip_fences(txt), simplifyVector = TRUE),
        error = \(e) NULL
    )
    if (is.null(obj)) {
        return(NULL)
    }
    df <- if (is.data.frame(obj)) {
        obj
    } else if (!is.null(obj$labels)) {
        obj$labels
    } else {
        NULL
    }
    if (is.null(df) || !all(c("row_id", "label") %in% names(df)) ||
        !nrow(df)) {
        return(NULL)
    }
    tibble::tibble(
        row_id = as.character(df$row_id),
        label = tolower(as.character(df$label)),
        rationale = if ("rationale" %in% names(df)) {
            as.character(df$rationale)
        } else {
            ""
        }
    ) |>
        dplyr::filter(row_id %in% allow_ids, label %in% valid) |>
        dplyr::distinct(row_id, .keep_all = TRUE)
}

#' Abort if outbound text carries any user PII identifier (privacy gate).
#' `pii` is mandatory: omitting it is a hard error, never a silent no-op. An
#' empty vector is a legitimate "nothing to check" (guard passes).
#' @param txt Outbound prompt text.
#' @param pii Character vector of identifier strings (fixed-substring match).
#' @returns Invisibly TRUE -- stop()s if any identifier is present.
assert_clean <- function(txt, pii) {
    hit <- pii[
        purrr::map_lgl(pii, \(p) stringr::str_detect(txt, stringr::fixed(p)))
    ]
    if (length(hit)) {
        stop(
            "PRIVACY ABORT: user identifier in outbound prompt: ",
            paste(hit, collapse = ", ")
        )
    }
    invisible(TRUE)
}
