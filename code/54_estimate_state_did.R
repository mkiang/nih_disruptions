## 54_estimate_state_did.R ----
##
## State-specific flagged-vocabulary DiD estimates from one pooled model.
##
## Inputs:
##    - data/geo_sample.parquet
## Outputs:
##    - data/state_did_estimates.parquet
##    - data/state_did_heterogeneity.parquet

## Imports ----
library(dplyr)
library(fixest)
library(tibble)
library(arrow)
library(here)
source(here::here("code", "utils.R"))

## Constants ----
MIN_FLAGGED_GRANTS <- 30L
CRITICAL_VALUE <- stats::qnorm(0.975)

## Options ----
fixest::setFixest_notes(FALSE)

## Data ----
geo_df <- arrow::read_parquet(here::here("data", "geo_sample.parquet")) |>
    dplyr::mutate(
        flag_post = flag01 * post,
        geo = factor(geo)
    )

eligible_states <- geo_df |>
    dplyr::filter(geo != "XX", post == 1, flag01 == 1) |>
    dplyr::summarize(n_flagged_grants = dplyr::n_distinct(core), .by = geo) |>
    dplyr::filter(n_flagged_grants >= MIN_FLAGGED_GRANTS) |>
    dplyr::pull(geo) |>
    as.character() |>
    sort()

## Pooled model ----
## The primary fixed effects plus state x year, with a flagged main effect
## and a flagged x post term for every state.
pooled_fit <- fixest::feols(
    late30 ~ i(geo, flag01) + i(geo, flag_post) |
        ic^yr + geo^yr + qoy + activity,
    data = geo_df,
    cluster = ~core
)

state_terms <- sprintf("geo::%s:flag_post", eligible_states)
state_coefs <- fixest::coeftable(pooled_fit)[state_terms, , drop = FALSE]

state_estimates <- tibble::tibble(
    geo = eligible_states,
    estimate = state_coefs[, "Estimate"],
    se = state_coefs[, "Std. Error"]
) |>
    dplyr::mutate(
        lower = estimate - CRITICAL_VALUE * se,
        upper = estimate + CRITICAL_VALUE * se
    )

## Heterogeneity test ----
## Equality of the eligible states' terms. Not wald(keep = "flag_post"),
## which tests all terms = 0, and not over all states, where states with
## one or two flagged grants dominate the statistic.
beta <- stats::coef(pooled_fit)[state_terms]
beta_vcov <- stats::vcov(pooled_fit)[state_terms, state_terms]
n_states <- length(beta)
contrast <- cbind(diag(n_states - 1), -1)
beta_diff <- contrast %*% beta
wald_stat <- as.numeric(
    t(beta_diff) %*%
        solve(contrast %*% beta_vcov %*% t(contrast)) %*%
        beta_diff
)

heterogeneity <- tibble::tibble(
    statistic = wald_stat,
    df = n_states - 1,
    p_value = stats::pchisq(wald_stat, n_states - 1, lower.tail = FALSE),
    n_states = n_states,
    min_flagged_grants = MIN_FLAGGED_GRANTS
)

## Save ----
arrow::write_parquet(
    state_estimates,
    here::here("data", "state_did_estimates.parquet")
)
arrow::write_parquet(
    heterogeneity,
    here::here("data", "state_did_heterogeneity.parquet")
)