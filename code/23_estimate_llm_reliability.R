## 23_estimate_llm_reliability.R ----
##
## Each LLM was assigned the same grant ten times so we could get some 
## sense of the impact of stochasticity (temperature is not settable in CLI). 
## Here, we quantify that stochasticity.
## 
## We use G-theory to partition the variance:
##    - G theory: 10.1016/j.caeai.2025.100481
##    - Variance decomp: https://arxiv.org/html/2601.02370
## 
##
## Input:  topic_validation/labels/llm_*_r<NN>.csv
##         data/validation_sample.parquet
## Output: data/reliability_test_retest.parquet
##         data/reliability_inter_model_pairwise.parquet
##         data/reliability_varpart.parquet
##         data/reliability_meta.rds

## Imports ----
library(dplyr)
library(tidyr)
library(purrr)
library(readr)
library(arrow)
library(fs)
library(here)
library(irr)
library(irrCAC)
library(lme4)

## Constants ----
LBL_DIR <- here::here("topic_validation", "labels")
## ORDER MATTERS HERE
VALID <- c("not_on_topic", "borderline", "on_topic")

## Data ----
files <- fs::dir_ls(LBL_DIR, regexp = "llm_.*_r[0-9]+[.]csv$")

raw_labels <- files |>
    purrr::map(\(f) {
        suppressWarnings(readr::read_csv(f, show_col_types = FALSE))
    }) |>
    purrr::list_rbind()
n_unparsed <- sum(raw_labels$label == "unparsed", na.rm = TRUE)

d <- raw_labels |>
    dplyr::filter(label %in% VALID) |>
    dplyr::mutate(
        model = coder_id,
        score = match(label, VALID) - 1L,
        bscore = as.integer(label == "on_topic")
    )

frame <- arrow::read_parquet(here::here("data", "validation_sample.parquet"))

models <- sort(unique(d$model))
reps <- sort(unique(d$rep))
grants <- sort(unique(d$row_id))

## Helper functions ----
pct_agree <- function(a, b) {
    ok <- !is.na(a) & !is.na(b)
    if (!sum(ok)) {
        NA_real_
    } else {
        mean(a[ok] == b[ok])
    }
}

wkappa2 <- function(a, b) {
    ok <- !is.na(a) & !is.na(b)
    if (sum(ok) < 2) {
        return(NA_real_)
    }
    irr::kappa2(cbind(a[ok], b[ok]), weight = "squared")$value
}

kripp_alpha_interval <- function(M) {
    a <- suppressWarnings(irr::kripp.alpha(t(M), method = "interval")$value)
    if (is.nan(a)) {
        NA_real_
    } else {
        a
    }
}

gwet_ac1 <- function(M) {
    keep <- rowSums(!is.na(M)) >= 2
    M <- M[keep, , drop = FALSE]
    irrCAC::gwet.ac1.raw(as.data.frame(M))$est$coeff.val
}

coeffs <- function(M) {
    prs <- utils::combn(ncol(M), 2, simplify = FALSE)
    pair_mean <- function(f) {
        mean(purrr::map_dbl(prs, \(p) f(M[, p[1]], M[, p[2]])), na.rm = TRUE)
    }
    list(
        pct = pair_mean(pct_agree),
        wkappa = pair_mean(wkappa2),
        kripp = kripp_alpha_interval(M),
        gwet = gwet_ac1(M)
    )
}

score_matrix <- function(df, rater_col, val_col) {
    w <- df |>
        dplyr::transmute(
            row_id,
            rater = .data[[rater_col]],
            val = .data[[val_col]]
        ) |>
        dplyr::distinct(row_id, rater, .keep_all = TRUE) |>
        tidyr::pivot_wider(names_from = rater, values_from = val)
    m <- as.matrix(w[, -1, drop = FALSE])
    rownames(m) <- w$row_id
    
    m
}

mode_score <- function(v) {
    v <- v[!is.na(v)]
    tb <- tabulate(v + 1L, 3)
    which(tb == max(tb))[1] - 1L
}

flip_share <- function(M) {
    mean(purrr::map_lgl(seq_len(nrow(M)), \(i) {
        v <- M[i, ]
        length(unique(v[!is.na(v)])) > 1
    }))
}

test_retest_one <- function(val_col) {
    models |>
        purrr::map(\(mm) {
            M <- score_matrix(dplyr::filter(d, model == mm), "rep", val_col)
            cf <- coeffs(M)
            unanimous <- mean(purrr::map_lgl(seq_len(nrow(M)), \(i) {
                length(unique(M[i, ][!is.na(M[i, ])])) == 1
            }))
            tibble::tibble(
                model = mm,
                n_reps = ncol(M),
                pct_identical = unanimous,
                pct_agree = cf$pct,
                wkappa = cf$wkappa,
                kripp = cf$kripp,
                gwet = cf$gwet
            )
        }) |>
        purrr::list_rbind()
}

test_retest <- dplyr::bind_rows(
    test_retest_one("bscore") |> dplyr::mutate(scale = "binary"),
    test_retest_one("score") |> dplyr::mutate(scale = "ordinal")
) |>
    dplyr::relocate(scale, .after = model)

inter_model_one <- function(val_col) {
    maj <- d |>
        dplyr::group_by(row_id, model) |>
        dplyr::summarize(v = mode_score(.data[[val_col]]), .groups = "drop")
    M <- score_matrix(maj, "model", "v")
    cf <- coeffs(M)
    pairs <- utils::combn(models, 2, simplify = FALSE) |>
        purrr::map(\(pr) {
            mm <- score_matrix(
                dplyr::filter(maj, model %in% pr),
                "model",
                "v"
            )
            tibble::tibble(
                model_a = pr[1],
                model_b = pr[2],
                wkappa = wkappa2(mm[, 1], mm[, 2])
            )
        }) |>
        purrr::list_rbind()
    summary <- tibble::tibble(
        n_models = ncol(M),
        pct_agree = cf$pct,
        wkappa = cf$wkappa,
        kripp = cf$kripp,
        gwet = cf$gwet
    )
    list(summary = summary, pairwise = pairs)
}

im_bin <- inter_model_one("bscore")
im_ord <- inter_model_one("score")
inter_model <- dplyr::bind_rows(
    im_bin$summary |> dplyr::mutate(scale = "binary"),
    im_ord$summary |> dplyr::mutate(scale = "ordinal")
) |>
    dplyr::relocate(scale)
inter_model_pairwise <- dplyr::bind_rows(
    im_bin$pairwise |> dplyr::mutate(scale = "binary"),
    im_ord$pairwise |> dplyr::mutate(scale = "ordinal")
) |>
    dplyr::relocate(scale)

## Variance partition ----
varpart_one <- function(val_col) {
    md <- d |>
        dplyr::transmute(
            val = .data[[val_col]],
            row_id,
            model = factor(model),
            rep = factor(rep)
        )
    fit <- lme4::lmer(
        val ~ 1 + (1 | row_id) + (1 | model) + (1 | rep),
        data = md,
        control = lme4::lmerControl(calc.derivs = FALSE)
    )
    vc <- as.data.frame(lme4::VarCorr(fit))
    v <- setNames(vc$vcov, vc$grp)
    vg <- v[["row_id"]]
    vm <- v[["model"]]
    vp <- v[["rep"]]
    ve <- v[["Residual"]]
    nm <- length(models)
    np <- length(reps)
    vt <- vg + vm + vp + ve
    tibble::tibble(
        source = c("grant", "model", "occasion", "residual"),
        variance = c(vg, vm, vp, ve),
        pct = 100 * c(vg, vm, vp, ve) / vt,
        g_rel = vg / (vg + ve / (nm * np)),
        d_abs = vg / (vg + vm / nm + vp / np + ve / (nm * np))
    )
}

varpart <- dplyr::bind_rows(
    varpart_one("score") |> dplyr::mutate(scale = "ordinal"),
    varpart_one("bscore") |> dplyr::mutate(scale = "binary")
) |>
    dplyr::relocate(scale)

## Per-grant stability ----
stab <- d |>
    dplyr::group_by(row_id) |>
    dplyr::summarize(
        n_runs = dplyr::n(),
        modal = mode_score(score),
        stability = mean(score == mode_score(score)),
        .groups = "drop"
    ) |>
    dplyr::mutate(modal_label = VALID[modal + 1L])

stability_by_label <- stab |>
    dplyr::group_by(level = modal_label) |>
    dplyr::summarize(
        n = dplyr::n(),
        mean_stability = mean(stability),
        .groups = "drop"
    ) |>
    dplyr::mutate(level_type = "modal_label")

stability_by_stratum <- stab |>
    dplyr::left_join(dplyr::select(frame, row_id, stratum), by = "row_id") |>
    dplyr::group_by(level = stratum) |>
    dplyr::summarize(
        n = dplyr::n(),
        mean_stability = mean(stability),
        .groups = "drop"
    ) |>
    dplyr::mutate(level_type = "stratum")

stability <- dplyr::bind_rows(stability_by_label, stability_by_stratum) |>
    dplyr::relocate(level_type)

## Order effects ----
order_df <- d |>
    dplyr::mutate(on_topic = as.integer(label == "on_topic")) |>
    dplyr::group_by(model, rep, batch_id) |>
    dplyr::mutate(
        batchmate_ontopic =
            (sum(on_topic) - on_topic) / pmax(dplyr::n() - 1, 1)
    ) |>
    dplyr::ungroup()
order_model <- stats::glm(
    on_topic ~ within_batch + batchmate_ontopic + factor(model),
    family = stats::binomial,
    data = order_df
)
order_coefs <- summary(order_model)$coefficients
order_effect <- tibble::tibble(
    term = rownames(order_coefs),
    estimate = order_coefs[, 1],
    p = order_coefs[, 4]
)

## Per-model flip rate ----
flip_one <- function(val_col) {
    models |>
        purrr::map(\(mm) {
            M <- score_matrix(dplyr::filter(d, model == mm), "rep", val_col)
            tibble::tibble(model = mm, flip_rate = flip_share(M))
        }) |>
        purrr::list_rbind()
}

flip_rate <- dplyr::bind_rows(
    flip_one("bscore") |> dplyr::mutate(scale = "binary"),
    flip_one("score") |> dplyr::mutate(scale = "ordinal")
) |>
    dplyr::relocate(scale, .after = model)

## Sample composition ----
meta <- list(
    models = models,
    reps = reps,
    n_grants = length(grants),
    n_rows = nrow(d),
    n_unparsed = n_unparsed,
    mean_stability = mean(stab$stability),
    pct_unanimous = mean(stab$stability[stab$n_runs >= 2] == 1)
)

## Save ----
arrow::write_parquet(
    test_retest,
    here::here("data", "reliability_test_retest.parquet")
)
arrow::write_parquet(
    inter_model_pairwise,
    here::here("data", "reliability_inter_model_pairwise.parquet")
)
arrow::write_parquet(
    varpart,
    here::here("data", "reliability_varpart.parquet")
)
saveRDS(meta, here::here("data", "reliability_meta.rds"))
