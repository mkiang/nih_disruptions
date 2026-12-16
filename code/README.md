# `code/`

AI Use: This `README` was generated using Claude Opus 4.8.

Numbered analysis pipeline, run in order. Each script loads its own libraries and reads prior steps'
outputs from disk. Shared helpers live in `utils.R` and `mk_nytimes.R`.

Inputs under `data_raw/` other than `data_raw/flagged_terms/` are not in this repository; they are archived in the [Stanford Digital Repository deposit](https://doi.org/10.25740/pf112vj2025).

## Data build

1. `01_parse_flagged_terms.R`: Parse the flagged ("disfavored") term list from the Nature-published PDF into a tidy (term, category) table.
    - **Inputs**: `data_raw/flagged_terms/52836226.pdf`
    - **Outputs**: `data/flagged_terms_2025.csv`
2. `02_pull_nih_reporter_data.R`: Pull NIH RePORTER API v2 records one (award-notice month x award type) slice at a time, caching each to disk (re-downloads the most recent month).
    - **Inputs**: NIH RePORTER API v2
    - **Outputs**: `data_raw/reporter_text/reporter_text_YYYYMM_typeN.rds`
3. `03_parse_grant_text.R`: Parse the cached RePORTER slices into tidy per-segment and per-grant (parent-preferred) text tables.
    - **Inputs**: `data_raw/reporter_text/*.rds`
    - **Outputs**: `data/grant_text_segments.parquet`, `data/grant_text.parquet`
4. `04_clean_awards.R`: Assemble the cached RePORTER slices into one award-segment dataframe.
    - **Inputs**: `data_raw/reporter_text/*.rds`
    - **Outputs**: `data/segments.parquet`
5. `05_pull_alltype_segments.R`: Every award segment of every application type for each grant in the award-segment table, so a continuation funded as an excluded type is observed rather than read as never made.
    - **Inputs**: `data/segments.parquet`
    - **Outputs**: `data_raw/reporter_alltype_full_20260827/`
6. `06_parse_alltype_segments.R`: The unrestricted-type segment list parsed to one row per segment, keeping only the types the main cache does not carry.
    - **Inputs**: `data_raw/reporter_alltype_full_20260827/`
    - **Outputs**: `data/alltype_segments.parquet`
7. `07_build_cohort.R`: Build the at-risk noncompeting-continuation cohort and compute each continuation's funding gap (next contiguous Type 5 within 60 days).
    - **Inputs**: `data/segments.parquet`, `data/alltype_segments.parquet`
    - **Outputs**: `data/atrisk_cohort.parquet`
8. `08_flag_terms.R`: Flag grants whose text contains flagged vocabulary and merge the flags onto the at-risk cohort.
    - **Inputs**: `data/flagged_terms_2025.csv`, `data/grant_text_segments.parquet`, `data/atrisk_cohort.parquet`
    - **Outputs**: `data/cohort_flagged.parquet`, `data/text_flags.parquet`
9. `09_build_analytic_sample.R`: Build the annual base and the quarterly modeling sample for the difference-in-differences models.
    - **Inputs**: `data/cohort_flagged.parquet`, `data/grant_text_segments.parquet`
    - **Outputs**: `data/analytic_base.parquet`, `data/analytic_sample.parquet`

## Flagged-vocabulary difference-in-differences + sensitivity

10. `10_estimate_diff_in_diffs.R`: Estimate the flagged-vocabulary DiD (flagged vs not flagged late issuance, 2025 vs 2013-2024) across all 16 specifications, quarterly (primary) and annual.
    - **Inputs**: `data/analytic_sample.parquet`, `data/analytic_base.parquet`
    - **Outputs**: `data/model_objects/did_forest_q.rds`, `did_forest_a.rds`
11. `11_check_pretrends.R`: Parallel-trends check for the flagged DiD — event study plus a 2023-onset placebo, primary specification (`s09`) only.
    - **Inputs**: `data/analytic_sample.parquet`
    - **Outputs**: `data/model_objects/sens_pretrends.rds`
12. `12_test_clustering_sensitivity.R`: Refit the primary DiD under alternative variance estimators (grant, IC, program officer, HC1).
    - **Inputs**: `data/analytic_sample.parquet`
    - **Outputs**: `data/model_objects/sens_clustering.rds`
13. `13_test_exposure_sensitivity.R`: Refit the primary spec under alternative exposure definitions (title only, author text, index terms, full text, high-precision, DEI only).
    - **Inputs**: `data/analytic_sample.parquet`
    - **Outputs**: `data/model_objects/sens_exposure.rds`
14. `14_test_anchor_sensitivity.R`: Refit the primary spec under the two exposure anchors — recent (primary) vs first segment (robustness).
    - **Inputs**: `data/analytic_sample.parquet`
    - **Outputs**: `data/model_objects/sens_anchor.rds`
15. `15_test_extended_robustness.R`: Coauthor-requested extended robustness for the flagged DiD — a lateness-threshold sweep (30/45/60/90 days), an at-risk-selection family (non-contiguous recode; due-date-anchored outcome), and budget-period coverage by era.
    - **Inputs**: `data/analytic_sample.parquet`, `data/analytic_base.parquet`, `data/cohort_flagged.parquet`
    - **Outputs**: `data/model_objects/{sens_threshold,sens_selection}.rds`, `data/{sens_extended_robustness,sens_bstart_shift,sens_coverage_holes}.parquet`
16. `16_test_permutation.R`: Randomization-inference falsification for the flagged DiD — permute the grant-level flag within IC (N = 10,000) and build the null distribution of `flag01:post`.
    - **Inputs**: `data/analytic_sample.parquet`, `config.yml`
    - **Outputs**: `data/model_objects/sens_permutation.rds`

## Validation & LLM reliability

17. `17_build_validation_sample.R`: Draw the frozen, stratified 400-grant manual-coding frame that measures keyword-flag precision.
    - **Inputs**: `data/cohort_flagged.parquet`, `data/grant_text.parquet`, `data/flagged_terms_2025.csv`
    - **Outputs**: `data/validation_sample.parquet`, `topic_validation/validation_sample.csv`
18. `18_build_validation_app.R`: Build the self-contained local web app humans use to code the validation sample. See `topic_validation/README.md`.
    - **Inputs**: `data/validation_sample.parquet`
    - **Outputs**: `topic_validation/validation_app.html`
19. `19_build_llm_sample.R`: Build the ranked LLM-panel frame (3,860 grants) — the 400 human-coded grants rank first, and the panel codes the first 1,400 (the 400 plus 1,000 more).
    - **Inputs**: `data/cohort_flagged.parquet`, `data/validation_sample.parquet`, `data/grant_text.parquet`, `data/flagged_terms_2025.csv`
    - **Outputs**: `data/validation_sample_llm.parquet`
20. `20_run_llm_panel.R`: Run the six-model LLM panel (Claude Opus/Sonnet/Haiku, GPT-5.5/5.4/5.4-mini) via CLIs, 10 replicates per grant.
    - **Inputs**: `data/validation_sample_llm.parquet`, `data/quarantine_unparseable.csv`
    - **Outputs**: `topic_validation/labels/llm_<id>_r<NN>.csv`, `data_raw/llm_coding/<id>/` (batch prompts, partial checkpoints, timing)
21. `21_flag_unparseable_grants.R`: Flag {model, grant} pairs a model keeps returning unparseable while reliable models coded fine (runs cyclically with `20`).
    - **Inputs**: `topic_validation/labels/llm_*_r*.csv`, `data_raw/llm_coding/<id>/partial_r<NN>.csv` (if present), the previous `data/quarantine_unparseable.csv`
    - **Outputs**: `data/quarantine_unparseable.csv`
22. `22_estimate_validation_metrics.R`: Consolidate the human app exports, then compute LLM precision and agreement vs the human ground truth (400) and LLM-vs-LLM agreement (1,400).
    - **Inputs**: `data/validation_sample.parquet`, `data/cohort_flagged.parquet`, `topic_validation/labels/`
    - **Outputs**: `data/validation_classifier.parquet`, `data/validation_human_kappa.parquet`, `data/validation_labels_aligned.parquet`, `topic_validation/labels/validation_<coder>.csv`
23. `23_estimate_llm_reliability.R`: Quantify LLM stochasticity from the 10 repeats per grant via a generalizability-theory variance decomposition.
    - **Inputs**: `topic_validation/labels/llm_*.csv`, `data/validation_sample.parquet`
    - **Outputs**: `data/reliability_test_retest.parquet`, `reliability_inter_model_pairwise.parquet`, `reliability_varpart.parquet`, `reliability_meta.rds`

## Topic classification & DiD

24. `24_build_classify_batchlist.R`: Build the fixed, resumable work-list for the LLM topic-classification deployment.
    - **Inputs**: `data/cohort_flagged.parquet`, `data/grant_text.parquet`, `data/flagged_terms_2025.csv`
    - **Outputs**: `data/classify_batchlist.parquet`
25. `25_classify_flagged.R`: Deploy the validated Sonnet classifier over every flagged grant (one topic label per grant), resumable and multi-worker, with a 3-model majority fallback on refusals.
    - **Inputs**: `data/classify_batchlist.parquet`, `data/cohort_flagged.parquet`, `data/quarantine_unparseable.csv`, `data_raw/llm_coding_full/partial_*.csv` (including `partial_frozen20260708.csv`)
    - **Outputs**: `data_raw/llm_coding_full/partial_w<k>.csv`, `data/topic_labels.parquet`
26. `26_estimate_topic_did.R`: Topic DiD (LLM-labeled exposure) — the gradient (primary) and within-flagged models across all 16 specs, quarterly and annual. The annual gradient model is fit but not saved.
    - **Inputs**: `data/analytic_sample.parquet`, `data/analytic_base.parquet`, `data/topic_labels.parquet`
    - **Outputs**: `data/model_objects/topic_did_forest_q.rds`, `topic_withinflag_forest_q.rds`, `topic_withinflag_forest_a.rds`
27. `27_check_topic_pretrends.R`: Parallel-trends check behind the topic DiDs (event study plus placebo).
    - **Inputs**: `data/analytic_sample.parquet`, `data/topic_labels.parquet`
    - **Outputs**: `data/model_objects/sens_topic_pretrends.rds`
28. `28_test_topic_clustering_sensitivity.R`: Variance-estimator sensitivity for the primary topic DiD.
    - **Inputs**: `data/analytic_sample.parquet`, `data/topic_labels.parquet`
    - **Outputs**: `data/model_objects/sens_topic_clustering.rds`
29. `29_test_topic_exposure_sensitivity.R`: Exposure-definition sensitivity for the primary topic DiD.
    - **Inputs**: `data/analytic_sample.parquet`, `data/topic_labels.parquet`
    - **Outputs**: `data/model_objects/sens_topic_exposure.rds`
30. `30_test_topic_anchor_sensitivity.R`: Exposure-anchor sensitivity for the primary topic DiD.
    - **Inputs**: `data/analytic_sample.parquet`, `data/topic_labels.parquet`
    - **Outputs**: `data/model_objects/sens_topic_anchor.rds`
31. `31_test_topic_contrast_sensitivity.R`: Alternative topic contrasts (drop-borderline, borderline-to-on, ordinal dose-response, on-vs-not-flagged, clean reference).
    - **Inputs**: `data/analytic_sample.parquet`, `data/topic_labels.parquet`
    - **Outputs**: `data/model_objects/sens_topic_contrasts.rds`
32. `32_test_topic_extended_robustness.R`: Extended robustness for the topic-gradient DiD (mirrors `15`) — outcome-definition threshold sweep and a due-date-anchored outcome.
    - **Inputs**: `data/analytic_sample.parquet`, `data/analytic_base.parquet`, `data/topic_labels.parquet`
    - **Outputs**: `data/model_objects/{sens_topic_threshold,sens_topic_selection}.rds`, `data/sens_topic_extended_robustness.parquet`

## Continuation issuance and institute variation

33. `33_fit_survival_never_issued.R`: Time to continuation issuance among at-risk segments by Kaplan-Meier, so a recent cohort's short follow-up is censored rather than counted as never-issuance.
    - **Inputs**: `data/cohort_flagged.parquet`, `data/grant_text_segments.parquet`, `data/analytic_base.parquet`
    - **Outputs**: `data/model_objects/sens_never_issued_km.rds`, `data/{sens_never_issued_km,sens_never_issued_km_milestones}.parquet`
34. `34_estimate_ic_variation.R`: Late-issuance rates and flagged-vocabulary share by administering institute.
    - **Inputs**: `data/analytic_sample.parquet`
    - **Outputs**: `data/ic_flagged_share.parquet`, `data/ic_late_rates.parquet`

## Figures

35. `35_fig01_delayed_continuations.R`: Figure 1 — delayed continuations (CDF plus trend).
    - **Inputs**: `data/analytic_sample.parquet`
    - **Outputs**: `plots/fig01_delayed_continuations.{pdf,jpg}`, `output/fig01_delayed_cdf.csv`, `fig01_delayed_trend.csv`
36. `36_figS01_consort.R`: eFigure 1 — CONSORT-style sample-flow diagram.
    - **Inputs**: `data/segments.parquet`, `data/cohort_flagged.parquet`, `data/grant_text_segments.parquet`
    - **Outputs**: `plots/figS01_consort.{pdf,jpg}`, `output/figS01_data.csv`, `data/consort_flow.parquet`
37. `37_figS02_llm_agreement.R`: eFigure 2 — LLM inter-model and test-retest agreement.
    - **Inputs**: `data/reliability_inter_model_pairwise.parquet`, `data/reliability_test_retest.parquet`
    - **Outputs**: `plots/figS02_llm_agreement.{pdf,jpg}`, `output/figS02_llm_agreement.csv`
38. `38_figS03_event_studies.R`: eFigure 3 — event-study plots (flagged and topic).
    - **Inputs**: `data/model_objects/{sens_pretrends,sens_topic_pretrends,did_forest_q,topic_did_forest_q}.rds`
    - **Outputs**: `plots/figS03_event_studies.{pdf,jpg}`, `output/figS03_event_studies.csv`
39. `39_figS04_n_over_time.R`: eFigure 4 — analytic sample size over time.
    - **Inputs**: `data/analytic_sample.parquet`
    - **Outputs**: `plots/figS04_n_over_time.{pdf,jpg}`, `output/figS04_data.csv`
40. `40_figS05_threshold_delay.R`: eFigure 5 — delay-threshold sensitivity.
    - **Inputs**: `data/analytic_sample.parquet`
    - **Outputs**: `plots/figS05_threshold_delay.{pdf,jpg}`, `output/figS05_threshold_delay.csv`
41. `41_figS06S08_spec_forests.R`: eFigures 6 and 8 — flagged- and topic-DiD specification forests.
    - **Inputs**: `data/model_objects/{did_forest_q,did_forest_a,topic_did_forest_q}.rds`
    - **Outputs**: `plots/figS06_spec_forest.{pdf,jpg}`, `output/figS06_spec_forest.csv`, `plots/figS08_topic_spec_forest.{pdf,jpg}`, `output/figS08_topic_spec_forest.csv`
42. `42_figS07_sensitivity_forest.R`: eFigure 7 — flagged-DiD sensitivity forest (anchor / exposure / clustering / extended robustness).
    - **Inputs**: `data/model_objects/{sens_anchor,sens_exposure,sens_clustering}.rds`, `data/sens_extended_robustness.parquet`
    - **Outputs**: `plots/figS07_sensitivity_forest.{pdf,jpg}`, `output/figS07_sensitivity_forest.csv`
43. `43_figS09_topic_sensitivity_forest.R`: eFigure 9 — topic-DiD sensitivity forest.
    - **Inputs**: `data/model_objects/{topic_did_forest_q,sens_topic_anchor,sens_topic_exposure,sens_topic_clustering,sens_topic_contrasts}.rds`, `data/sens_topic_extended_robustness.parquet`
    - **Outputs**: `plots/figS09_topic_sensitivity_forest.{pdf,jpg}`, `output/figS09_topic_sensitivity_forest.csv`
44. `44_figS10_permutation.R`: eFigure 10 — randomization-inference (permutation) null distribution.
    - **Inputs**: `data/model_objects/sens_permutation.rds`
    - **Outputs**: `plots/figS10_permutation.{pdf,jpg}`, `output/figS10_permutation.csv`
45. `45_figS11_ic_contrast.R`: eFigure 11 — delayed issuance by institute, flagged vs not flagged.
    - **Inputs**: `data/ic_late_rates.parquet`
    - **Outputs**: `plots/figS11_ic_contrast.{pdf,jpg}`, `output/figS11_ic_contrast_data.csv`
46. `46_figS12_never_issued.R`: eFigure 12 — cumulative incidence of continuation issuance (Kaplan-Meier).
    - **Inputs**: `data/{sens_never_issued_km,sens_never_issued_km_milestones}.parquet`
    - **Outputs**: `plots/figS12_never_issued.{pdf,jpg}`, `output/figS12_never_issued_data.csv`

## Tables

47. `47_render_tables.R`: Render each numbered table QMD in `qmd/` to standalone HTML (each QMD also rewrites its `output/tbl*.csv`). The 11 tables are itemized in the root `README.md`.
    - **Inputs**: `qmd/NN_*.qmd`
    - **Outputs**: `qmd/NN_*.html`, `output/tbl*.csv`

## State explorer (branch `state-explorer`, not peer reviewed)

*Builds the state and congressional district web app in `./webapp`. Not part of the peer-reviewed analysis.*

50. `50_parse_org_geography.R`: *Awardee institution location for each analytic continuation segment, parsed from the cached RePORTER slices.*
    - **Inputs**: `data_raw/reporter_text/*.rds`, `data/analytic_sample.parquet`
    - **Outputs**: `data/org_geography.parquet`
51. `51_pull_cong_dist.R`: *The RePORTER congressional district for each analytic continuation segment, 500 application IDs per request.*
    - **Inputs**: `data/org_geography.parquet`
    - **Outputs**: `data_raw/reporter_congdist_20261216/congdist_<key>.rds`
52. `52_parse_cong_dist.R`: *The district cache parsed to one row per segment; IDs the API did not return are labeled.*
    - **Inputs**: `data_raw/reporter_congdist_20261216/*.rds`, `data/org_geography.parquet`
    - **Outputs**: `data/cong_dist.parquet`
53. `53_build_geo_sample.R`: *The analytic sample with state, the institution's most common reported district, topic group, each continuation's award amount, and the model variables.*
    - **Inputs**: `data/analytic_sample.parquet`, `data/org_geography.parquet`, `data/cong_dist.parquet`, `data/topic_labels.parquet`, `data/segments.parquet`
    - **Outputs**: `data/geo_sample.parquet`
54. `54_estimate_state_did.R`: *State-specific flagged-vocabulary DiD estimates from one pooled model (the primary fixed effects plus state x year) and a joint equality test across eligible states.*
    - **Inputs**: `data/geo_sample.parquet`
    - **Outputs**: `data/state_did_estimates.parquet`, `data/state_did_heterogeneity.parquet`
55. `55_build_app_data.R`: *National, state, and district summaries for the web app as JSON.*
    - **Inputs**: `data/geo_sample.parquet`, `data/state_did_estimates.parquet`, `data/state_did_heterogeneity.parquet`, `data/model_objects/did_forest_q.rds`
    - **Outputs**: `webapp/data/national.json`, `webapp/data/states.json`, `webapp/data/districts.json`

## Extract verification

Added at a reviewer's suggestion to test the integrity of the RePORTER extract against independently
constructed sources. Not part of the analytic pipeline and not needed to reproduce the manuscript.

90. `90_pull_reporter_by_fy_ic.R`: A second cache of the record set, sharded by fiscal year, IC, and subproject status instead of by award-notice month and award type.
    - **Inputs**: NIH RePORTER API v2
    - **Outputs**: `data_raw/reporter_text_verify_20260826/`
91. `91_compare_pulls.R`: Record-level agreement between the two caches, and support-year continuity measured identically on both.
    - **Inputs**: `data_raw/reporter_text/`, `data_raw/reporter_text_verify_20260826/`, `data/analytic_sample.parquet`
    - **Outputs**: `data/verify_pull_summary.parquet`, `data/verify_pull_discordant.parquet`, `data/verify_duplicates.parquet`, `data/verify_page_geometry.parquet`, `data/verify_october.parquet`, `data/verify_gap_years.parquet`
92. `92_pull_exporter_bulk.R`: The RePORTER annual bulk project files, published through a different channel than the paginated API.
    - **Inputs**: NIH RePORTER bulk downloads
    - **Outputs**: `data_raw/exporter_verify_20260827/RePORTER_PRJ_C_FYYYYY.zip`
93. `93_check_support_year_gaps.R`: Whether each interior gap in a grant's support-year sequence is an unfunded year or a record the API cache failed to return.
    - **Inputs**: `data/segments.parquet`, `data_raw/exporter_verify_20260827/`
    - **Outputs**: `data/verify_exporter_coverage.parquet`, `data/verify_gap_year_sources.parquet`

## Utility files

- `utils.R`: Shared stateless helpers and constants — the model specifications (`return_model_specs()`), `is_primary_mech()`, Wilson intervals, the figure palette/theme constants, formatters, and the LLM classifier rubric. Sourced by the estimation, figure, and table scripts.
- `mk_nytimes.R`: Custom NYTimes-style ggplot2 theme (`mk_nytimes()`); sourced by the figure scripts.
- `utils_state_app.R`: *The Table 1 builder for the state explorer (`build_table1()`); sourced by `55_build_app_data.R`.*
- `secrets_example.R`: Template for `secrets.R` — defines `PII`, the strings scrubbed from outbound API calls. Copy to `secrets.R` and fill in.
- `secrets.R`: **`gitignore`d** (holds the real PII scrub list); never committed.
