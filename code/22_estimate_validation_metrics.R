## 22_estimate_validation_metrics.R ----
##
## Get LLM precision and agreement metrics. Human coders are ground truth and
## we compare the 400 grant sample against LLMs. In addition, we run the
## LLM-vs-LLM agreement (how much do LLM's agree with each other) on sample of
## 1400. This script does *not* do the replicate test-retest stuff.
## 
## WARNING: This means you have to run the human validation step FIRST. So do
## that and then put the human validation results in ./topic_validation/labels/exports
## 
## NOTE: Our primary estimate is the "binary" version where the classification
## is "on-topic" vs ["borderline" and "off-topic"] which we assume is
## conceptually conservative (i.e., "definitely on topic" vs "not definitely
## on topic"), but all the weighted estimates are across the full three
## level grades.
##
## Before computing metrics, this consolidates each human rater's raw app
## export (topic_validation/labels/exports/) by re-keying labels onto the
## frozen sample, writing one canonical labels/validation_<coder_id>.csv per
## rater.
##
## Input:  data/validation_sample.parquet
##         data/cohort_flagged.parquet
##         topic_validation/labels/exports/validation_human_*.csv
##         topic_validation/labels/*.csv
## Output: topic_validation/labels/validation_<coder_id>.csv
##         data/validation_human_kappa.parquet
##         data/validation_classifier.parquet
##         data/validation_labels_aligned.parquet

## Imports ----
library(dplyr)
library(tidyr)
library(purrr)
library(readr)
library(stringr)
library(arrow)
library(fs)
library(here)

## Constants ----
## ORDER MATTERS HERE: low to high
VALID <- c("not_on_topic", "borderline", "on_topic")
LBL_DIR <- here::here("topic_validation", "labels")
EXPORTS <- fs::path(LBL_DIR, "exports")

## Data ----
frame <- arrow::read_parquet(here::here("data", "validation_sample.parquet"))

## NOTE: This file should only be run *after* you have done some human
## validations
files <- if (fs::dir_exists(LBL_DIR)) {
    fs::dir_ls(LBL_DIR, glob = "*.csv")
} else {
    character(0)
}
if (length(files) == 0) {
    stop("no coder label files in topic_validation/labels/")
}

## Consolidate human rater labels ----
raw_human <- if (fs::dir_exists(EXPORTS)) {
    fs::dir_ls(EXPORTS, regexp = "/validation_human_.*\\.csv$")
} else {
    character(0)
}

if (length(raw_human) > 0) {
    frozen <- dplyr::select(frame, core, frozen_row_id = row_id)
    cf_map <- arrow::read_parquet(
        here::here("data", "cohort_flagged.parquet")
    ) |>
        dplyr::transmute(appl_id = as.character(appl_id), core) |>
        dplyr::distinct()

    keyed <- raw_human |>
        purrr::map(
            \(f) readr::read_csv(f, col_types = readr::cols(.default = "c"))
        ) |>
        purrr::list_rbind() |>
        dplyr::filter(label %in% VALID) |>
        dplyr::mutate(appl_id = sub("^g", "", row_id)) |>
        dplyr::left_join(cf_map, by = "appl_id") |>
        dplyr::inner_join(frozen, by = "core") |>
        dplyr::group_by(coder_id, frozen_row_id) |>
        dplyr::slice_tail(n = 1) |>
        dplyr::ungroup() |>
        dplyr::transmute(
            coder_id,
            row_id = frozen_row_id,
            label,
            rationale = dplyr::coalesce(rationale, "")
        )

    keyed |>
        dplyr::group_split(coder_id) |>
        purrr::walk(\(d) {
            readr::write_csv(
                d,
                fs::path(LBL_DIR, paste0("validation_", d$coder_id[1], ".csv"))
            )
        })
}

## Re-list after consolidation so a canonical rater file written just above is
## picked up on this same run (the early snapshot predates those writes).
files <- fs::dir_ls(LBL_DIR, glob = "*.csv")

labs <- files |>
    purrr::map(\(f) readr::read_csv(f, show_col_types = FALSE)) |>
    purrr::list_rbind() |>
    dplyr::filter(label %in% VALID) |>
    dplyr::mutate(is_human = stringr::str_starts(coder_id, "human_")) |>
    dplyr::semi_join(frame, by = "row_id")

humans <- sort(unique(labs$coder_id[labs$is_human]))
llms <- sort(unique(labs$coder_id[!labs$is_human]))

## Helper functions ----
## Use majority label across replicates and if tied, choose lower level 
mode_label <- function(v) {
    v <- v[!is.na(v)]
    if (!length(v)) {
        return(NA_character_)
    }
    tb <- sort(table(factor(v, VALID)), decreasing = TRUE)
    top <- names(tb)[tb == max(tb)]
    VALID[min(match(top, VALID))]
}

## collapse a label vector to the binary clearly-on-topic contrast
to_binary <- function(x) {
    dplyr::if_else(x == "on_topic", "on_topic", "not_on_topic")
}

## Proportion taking into account the design weights
wprop <- function(df, truthcol, positive) {
    df <- df |> dplyr::filter(!is.na(.data[[truthcol]]))
    if (!nrow(df)) {
        return(tibble::tibble(p = NA, lower = NA, upper = NA, n = 0L))
    }

    df <- df |> dplyr::mutate(x = as.integer(.data[[truthcol]] %in% positive))
    st <- df |>
        dplyr::group_by(stratum) |>
        dplyr::summarize(
            W = sum(weight),
            ph = mean(x),
            nh = dplyr::n(),
            .groups = "drop"
        )
    p <- sum(st$W * st$ph) / sum(st$W)
    v <- sum(st$W^2 * st$ph * (1 - st$ph) / pmax(st$nh, 1)) / sum(st$W)^2
    se <- sqrt(v)

    tibble::tibble(
        p = p,
        lower = max(0, p - 1.96 * se),
        upper = min(1, p + 1.96 * se),
        n = nrow(df)
    )
}

## Precision by different "borderline" assignments
precision_block <- function(df, truthcol) {
    subs <- list(
        overall = df,
        title_only = df |> dplyr::filter(is_title),
        DEI = df |> dplyr::filter(cat_DEI),
        Gender = df |> dplyr::filter(cat_Gender),
        nmatch_1 = df |> dplyr::filter(n_matched == 1),
        nmatch_2 = df |> dplyr::filter(n_matched == 2),
        nmatch_3ge = df |> dplyr::filter(n_matched >= 3)
    )
    one <- function(nm) {
        s <- wprop(subs[[nm]], truthcol, "on_topic")
        l <- wprop(subs[[nm]], truthcol, c("on_topic", "borderline"))
        tibble::tibble(
            subgroup = nm,
            n = s$n,
            strict = s$p,
            strict_lower = s$lower,
            strict_upper = s$upper,
            lenient = l$p,
            lenient_lower = l$lower,
            lenient_upper = l$upper
        )
    }
    purrr::map(names(subs), one) |>
        purrr::list_rbind()
}

## Calculate Cohen kappa via irr. Use quadratic weights for three-level and
## unweighted for binary
wkappa <- function(a, b, weighted = TRUE) {
    ai <- match(a, VALID) - 1
    bi <- match(b, VALID) - 1
    ok <- !is.na(ai) & !is.na(bi)
    if (sum(ok) < 2) {
        return(NA_real_)
    }
    w <- if (weighted) {
        "squared"
    } else {
        "unweighted"
    }
    irr::kappa2(cbind(ai[ok], bi[ok]), weight = w)$value
}

kappa_u <- function(a, b) {
    ok <- !is.na(a) & !is.na(b)
    if (sum(ok) < 2) {
        return(NA_real_)
    }
    k <- irr::kappa2(cbind(a[ok], b[ok]), weight = "unweighted")$value
    if (is.nan(k)) {
        NA_real_
    } else {
        k
    }
}

## Classifier vs human performance metrics 
classifier_row <- function(pred, ref) {
    ok <- !is.na(pred) & !is.na(ref)
    pred <- pred[ok]
    ref <- ref[ok]
    p <- pred == "on_topic"
    r <- ref == "on_topic"
    tp <- sum(p & r)
    fp <- sum(p & !r)
    fn <- sum(!p & r)
    tn <- sum(!p & !r)
    safe <- function(num, den) {
        if (den == 0) {
            NA_real_
        } else {
            num / den
        }
    }
    sens <- safe(tp, tp + fn)
    spec <- safe(tn, tn + fp)

    ## clear cases (neither side hedged to borderline)
    keep <- pred != "borderline" & ref != "borderline"

    tibble::tibble(
        n = length(pred),
        prevalence_on_topic = mean(r),
        ## primary
        kappa_strict = kappa_u(p, r),
        ppv = safe(tp, tp + fp),
        npv = safe(tn, tn + fn),
        sensitivity = sens,
        specificity = spec,
        f1 = safe(2 * tp, 2 * tp + fp + fn),
        balanced_accuracy = (sens + spec) / 2,
        ## supplemental
        accuracy_3way = mean(pred == ref),
        wkappa_ordinal = wkappa(pred, ref),
        kappa_drop_borderline = kappa_u(
            pred[keep] == "on_topic",
            ref[keep] == "on_topic"
        ),
        n_drop_borderline = sum(keep)
    )
}

## Consensus label per row ----
per_row <- labs |>
    dplyr::group_by(row_id) |>
    dplyr::summarize(
        human_truth = if (length(humans)) {
            mode_label(label[is_human])
        } else {
            NA_character_
        },
        human_agree = if (length(humans) >= 2) {
            dplyr::n_distinct(label[is_human]) == 1 & sum(is_human) >= 2
        } else {
            NA
        },
        panel = mode_label(label[!is_human]),
        .groups = "drop"
    )

dat <- frame |> dplyr::left_join(per_row, by = "row_id")

prim <- dat |> dplyr::filter(stratum %in% c("T", "P_rest"))
f_stratum_rows <- dat |> dplyr::filter(stratum == "F")

## Precision ----
precision <- dplyr::bind_rows(
    if (length(humans) >= 1) {
        precision_block(prim, "human_truth") |>
            dplyr::mutate(source = "human")
    },
    precision_block(prim, "panel") |> dplyr::mutate(source = "panel")
)

## Rare-category counts (raw) ----
truth_for_counts <- if (length(humans)) {
    "human_truth"
} else {
    "panel"
}

rare_counts <- c("cat_Climate", "cat_Vaccine", "cat_Misinfo") |>
    purrr::map(\(cc) {
        d <- prim |>
            dplyr::filter(.data[[cc]], !is.na(.data[[truth_for_counts]]))
        tibble::tibble(
            category = stringr::str_remove(cc, "cat_"),
            n = nrow(d),
            n_on_topic = sum(d[[truth_for_counts]] == "on_topic"),
            n_borderline = sum(d[[truth_for_counts]] == "borderline"),
            n_not_on_topic = sum(d[[truth_for_counts]] == "not_on_topic"),
            truth_source = truth_for_counts
        )
    }) |>
    purrr::list_rbind()

## Label matrices ----
wide_h <- labs |>
    dplyr::filter(is_human) |>
    dplyr::select(row_id, coder_id, label) |>
    tidyr::pivot_wider(names_from = coder_id, values_from = label)

model_mode <- labs |>
    dplyr::filter(!is_human) |>
    dplyr::group_by(coder_id, row_id) |>
    dplyr::summarize(label = mode_label(label), .groups = "drop")

## Human-human agreement ----
human_kappa <- if (length(humans) >= 2) {
    utils::combn(humans, 2, simplify = FALSE) |>
        purrr::map(\(pr) {
            a <- wide_h[[pr[1]]]
            b <- wide_h[[pr[2]]]
            ok <- !is.na(a) & !is.na(b)
            tibble::tibble(
                coder_a = pr[1],
                coder_b = pr[2],
                n = sum(ok),
                wkappa = wkappa(a, b),
                binary_kappa = wkappa(to_binary(a), to_binary(b), weighted = FALSE),
                pct_agree_3way = mean(a[ok] == b[ok]),
                pct_agree_binary = mean(to_binary(a[ok]) == to_binary(b[ok]))
            )
        }) |>
        purrr::list_rbind()
} else {
    tibble::tibble(
        coder_a = character(),
        coder_b = character(),
        n = integer(),
        wkappa = double(),
        binary_kappa = double(),
        pct_agree_3way = double(),
        pct_agree_binary = double()
    )
}

## Classifier vs human ----
ref_col <- if (length(humans) >= 1) {
    "human_truth"
} else {
    "panel"
}
vs_lab <- if (length(humans) >= 1) {
    "human_consensus"
} else {
    "panel_majority"
}
ref_tbl <- dat |>
    dplyr::transmute(row_id, ref = .data[[ref_col]]) |>
    dplyr::filter(!is.na(ref))

preds <- dplyr::bind_rows(
    if (length(humans) >= 1) {
        dat |>
            dplyr::transmute(scope = "panel_majority", row_id, pred = panel)
    },
    model_mode |> dplyr::transmute(scope = coder_id, row_id, pred = label)
)

classifier <- preds |>
    dplyr::inner_join(ref_tbl, by = "row_id") |>
    dplyr::group_by(scope) |>
    dplyr::group_modify(\(g, k) classifier_row(g$pred, g$ref)) |>
    dplyr::ungroup() |>
    dplyr::mutate(vs = vs_lab, .after = scope) |>
    dplyr::arrange(dplyr::desc(kappa_strict))

## Aligned labels 
aligned <- preds |>
    tidyr::pivot_wider(names_from = scope, values_from = pred) |>
    dplyr::inner_join(ref_tbl, by = "row_id") |>
    dplyr::rename(!!vs_lab := ref)

f_stratum_prop <- wprop(f_stratum_rows, truth_for_counts, "on_topic")
meta <- list(
    n_total = nrow(dat),
    n_by_stratum = table(dat$stratum),
    n_prim = nrow(prim),
    humans = humans,
    llms = llms,
    n_human_disagree = if (length(humans) >= 2) {
        sum(prim$human_agree == FALSE, na.rm = TRUE)
    } else {
        NA_integer_
    },
    f_stratum_strict = f_stratum_prop$p,
    f_stratum_n = f_stratum_prop$n,
    truth_source = truth_for_counts
)

## Save ----
arrow::write_parquet(
    human_kappa,
    here::here("data", "validation_human_kappa.parquet")
)
arrow::write_parquet(
    classifier,
    here::here("data", "validation_classifier.parquet")
)
arrow::write_parquet(
    aligned,
    here::here("data", "validation_labels_aligned.parquet")
)
