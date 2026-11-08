## 16_test_permutation.R ----
##
## Randomization-inference falsification for the flagged-vocabulary DiD. Under
## the sharp null of no flag effect, the flagged label is exchangeable within
## administering institute. We permute the grant-level flag within IC (holding
## each IC's flagged count fixed), refit the primary specification, and build
## the null distribution of the flag01:post coefficient. The observed estimate
## is compared to this null. Standard errors are irrelevant here, so fits are
## unclustered for speed; the permutation p-value complements the clustered CI.
##
## Input:  data/analytic_sample.parquet
##         config.yml
## Output: data/model_objects/sens_permutation.rds

## Imports ----
library(dplyr)
library(lubridate)
library(fixest)
library(arrow)
library(fs)
library(here)

## Options ----
fixest::setFixest_notes(FALSE)
N_PERM <- 10000L
PROJECT_SEED <- config::get("project_seed", file = here::here("config.yml"))

## Data ----
seg <- arrow::read_parquet(here::here("data", "analytic_sample.parquet")) |>
    dplyr::mutate(
        late30 = as.integer(gap > 30),
        flag01 = as.integer(fl_noidx_any),
        yr = budget_year,
        qoy = as.character(lubridate::quarter(budget_quarter)),
        post = as.integer(budget_year >= 2025)
    ) |>
    dplyr::select(core, late30, ic, yr, qoy, post, activity, flag01)

grant_tab <- seg |>
    dplyr::group_by(core) |>
    dplyr::summarize(ic = dplyr::first(ic), flag01 = dplyr::first(flag01), .groups = "drop")

## Processing ----
observed <- 100 * unname(stats::coef(
    fixest::feols(late30 ~ flag01 + flag01:post | ic^yr + qoy + activity, data = seg)
)["flag01:post"])

seg_core <- seg$core
set.seed(PROJECT_SEED)
null_pp <- vapply(seq_len(N_PERM), function(b) {
    perm <- grant_tab |>
        dplyr::group_by(ic) |>
        dplyr::mutate(flagp = sample(flag01)) |>
        dplyr::ungroup()
    d <- dplyr::mutate(seg, flagp = perm$flagp[match(seg_core, perm$core)])
    100 * unname(stats::coef(
        fixest::feols(late30 ~ flagp + flagp:post | ic^yr + qoy + activity, data = d)
    )["flagp:post"])
}, numeric(1))

p_emp <- (1 + sum(abs(null_pp) >= abs(observed))) / (N_PERM + 1)

## Save ----
fs::dir_create(here::here("data", "model_objects"))
saveRDS(
    list(
        observed = observed,
        null = null_pp,
        p_value = p_emp,
        n_perm = N_PERM,
        seed = PROJECT_SEED
    ),
    here::here("data", "model_objects", "sens_permutation.rds"),
    compress = "xz"
)
