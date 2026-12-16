# `data/`

AI Use: This `README` was generated using Claude Opus 4.8.

Analysis tables produced by the scripts in `./code`.

## `flagged_terms_2025.csv`
The flagged ("disfavored") vocabulary as a tidy (term, category) table.

## `grant_text.parquet`
Per-grant text: title, abstract, index terms, public-health relevance. (`gitignore`d; ~925 MB, over GitHub's file-size limit. Rebuilt by `code/03` from `data_raw/reporter_text/`. Archived in the [Stanford Digital Repository deposit](https://doi.org/10.25740/pf112vj2025).)

## `grant_text_segments.parquet`
Per-segment text, one row per award segment. (`gitignore`d; ~2.1 GB, over GitHub's file-size limit. Rebuilt by `code/03` from `data_raw/reporter_text/`. Archived in the [Stanford Digital Repository deposit](https://doi.org/10.25740/pf112vj2025).)

## `segments.parquet`
Award-segment dataframe assembled from the raw RePORTER cache.

## `atrisk_cohort.parquet`
At-risk noncompeting-continuation cohort with each continuation's funding gap.

## `text_flags.parquet`
Per-grant flagged-vocabulary indicators (incremental cache).

## `cohort_flagged.parquet`
The at-risk cohort with flagged-vocabulary indicators merged on.

## `analytic_base.parquet`
Annual analytic base for the difference-in-differences models.

## `analytic_sample.parquet`
Quarterly modeling sample for the difference-in-differences models.

## `sens_extended_robustness.parquet`
Flagged-DiD extended-robustness estimates — lateness-threshold sweep and at-risk-selection family.

## `sens_bstart_shift.parquet`
Coverage of the continuation budget period by era — how often the new period begins after the previous one ended.

## `sens_coverage_holes.parquet`
Continuations whose successor budget period began beyond the at-risk window, by era.

## `sens_never_issued_km.parquet`
Kaplan-Meier cumulative-incidence curves for continuation issuance, by era and flag.

## `sens_never_issued_km_milestones.parquet`
Cumulative incidence read at each stratum's full follow-up, the figures' point estimates.

## `ic_flagged_share.parquet`
Flagged-vocabulary share within each administering institute.

## `ic_late_rates.parquet`
Delayed-issuance rates by institute, era, and flag, with Wilson intervals.

## `alltype_segments.parquet`
Segments of application types the main cache does not request (3, 4C, 4N, 6, 7, 8, 9). `code/07` drops type 3 (supplements) and uses the rest to recover continuations that would otherwise read as never made.

## `sens_topic_extended_robustness.parquet`
Topic-gradient DiD extended-robustness estimates — threshold sweep and due-date-anchored outcome.

## `validation_sample.parquet`
Frozen 400-grant stratified human-coding frame for keyword-flag precision.

## `validation_sample_llm.parquet`
Frozen, ranked LLM-panel frame (3,860 grants); the panel codes the first 1,400 — the 400 human-coded grants plus 1,000 more.

## `quarantine_unparseable.csv`
{model, grant} pairs a model repeatedly returned unparseable while reliable models coded fine.

## `validation_human_kappa.parquet`
Human inter-rater agreement (kappa) on the validation frame.

## `validation_classifier.parquet`
LLM classifier metrics vs the human ground truth.

## `validation_labels_aligned.parquet`
Human and LLM labels aligned per grant.

## `reliability_test_retest.parquet`
Test-retest reliability from the 10 repeats per grant.

## `reliability_inter_model_pairwise.parquet`
Pairwise inter-model agreement across the six-model panel.

## `reliability_varpart.parquet`
Generalizability-theory variance partition of the LLM labels.

## `reliability_meta.rds`
Reliability-run metadata (counts and model roster).

## `classify_batchlist.parquet`
Frozen work-list for the LLM topic-classification deployment.

## `topic_labels.parquet`
Consolidated per-grant topic labels (the LLM-classified topic exposure).

## `consort_flow.parquet`
Sample-flow node labels and counts for the CONSORT-style diagram (eFigure 1); written by the CONSORT figure script and read by the supplement for inline counts.

## State explorer (branch `state-explorer`, not peer reviewed)

*Written by `code/50`-`55` for the state and congressional district web app in `./webapp`.*

- `org_geography.parquet` — *awardee institution name, IPF code, state, ZIP code, and country for each analytic continuation segment.*
- `cong_dist.parquet` — *the RePORTER congressional district for each analytic continuation segment, with the pull date. IDs the API did not return are labeled `not_returned`.*
- `geo_sample.parquet` — *the analytic sample with the model variables, topic group, state (`XX` outside the 50 states and DC), the institution's district, and each continuation's award amount (`next_amount`; missing for the few continuations recovered from other award types).*
- `state_did_estimates.parquet` — *state-specific flagged-vocabulary DiD estimates from one pooled model, for states with at least 30 flagged grants with a 2025-2026 continuation.*
- `state_did_heterogeneity.parquet` — *the joint test that those state estimates are equal.*

## Extract verification

Written by `code/91` and `code/93`; read by nothing in the analytic pipeline.

- `verify_pull_summary.parquet` — record-level agreement between the two independently sharded pulls.
- `verify_pull_discordant.parquet` — the records that differ, with the reason for each.
- `verify_duplicates.parquet` — application IDs returned more than once, by page position.
- `verify_page_geometry.parquet` — where in each slice a duplicate or omission fell.
- `verify_october.parquet` — the institute-year-by-type October cells that return zero records.
- `verify_exporter_coverage.parquet` — API cache vs the annual bulk files, by fiscal year.
- `verify_gap_years.parquet` — interior gaps in each grant's support-year sequence.
- `verify_gap_year_sources.parquet` — whether each gap year is unfunded or an omission from the pull.

## `model_objects/`

Fitted model objects, mostly `feols` (plus a Kaplan-Meier fit and a permutation null distribution).

- `did_forest_q.rds` — flagged-vocabulary DiD, quarterly (all 16 specs).
- `did_forest_a.rds` — flagged-vocabulary DiD, annual.
- `sens_pretrends.rds` — flagged-DiD parallel-trends (event study + placebo).
- `sens_clustering.rds` — flagged-DiD variance-estimator sensitivity.
- `sens_exposure.rds` — flagged-DiD exposure-definition sensitivity.
- `sens_anchor.rds` — flagged-DiD exposure-anchor sensitivity.
- `sens_threshold.rds` — flagged-DiD outcome-definition (lateness-threshold) sensitivity.
- `sens_selection.rds` — flagged-DiD at-risk-selection sensitivity.
- `sens_permutation.rds` — flagged-DiD randomization-inference (permutation) null.
- `sens_never_issued_km.rds` — Kaplan-Meier fits for time to continuation issuance.
- `topic_did_forest_q.rds` — topic-gradient DiD, quarterly.
- `topic_withinflag_forest_q.rds` — within-flagged topic DiD, quarterly.
- `topic_withinflag_forest_a.rds` — within-flagged topic DiD, annual.
- `sens_topic_pretrends.rds` — topic-DiD parallel-trends.
- `sens_topic_clustering.rds` — topic-DiD variance-estimator sensitivity.
- `sens_topic_exposure.rds` — topic-DiD exposure-definition sensitivity.
- `sens_topic_anchor.rds` — topic-DiD exposure-anchor sensitivity.
- `sens_topic_contrasts.rds` — topic-DiD alternative-contrast sensitivity.
- `sens_topic_threshold.rds` — topic-DiD outcome-definition (lateness-threshold) sensitivity.
- `sens_topic_selection.rds` — topic-DiD at-risk-selection sensitivity.
