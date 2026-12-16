## Flagged Vocabulary and Delays in NIH Grant Continuations

<p align="center">
<img src="./plots/fig01_delayed_continuations.jpg" width="750px" style="display: block; margin: auto;" />
</p>

This repository, [`nih_disruptions`](https://github.com/mkiang/nih_disruptions/), contains the reproducible code and data for our Brief Report, ["Flagged Vocabulary and Delays in NIH Grant Continuations"](https://doi.org/10.1001/jamahealthforum.2026.4578), at *JAMA Health Forum*.

Using NIH RePORTER award records, we first used difference-in-differences to quantify the differential delay in noncompeting grant continuations (i.e., a continuation issued more than 30 days late) among grants containing "disfavored" words (compared to those that do not) starting in 2025. Next, we used a large language model (Claude Sonnet 5), selected from a panel of six large language models, to classify flagged grants as on-topic or not on-topic (e.g., grants about gender inequity vs grants using gender as a prespecified covariate) and fit a three-level difference-in-differences to estimate the heterogeneous effect of containing a flagged word and being on-topic, or containing a flagged word and not being on-topic.

The full citation is:

> Kiang MV, Tsai AC. Flagged vocabulary and delays in NIH grant continuations. *JAMA Health Forum*. 2026;7(12):e264578. doi:[10.1001/jamahealthforum.2026.4578](https://doi.org/10.1001/jamahealthforum.2026.4578)

The code and data as they stood at publication are in the [`at-publication`](https://github.com/mkiang/nih_disruptions/releases/tag/at-publication) release. We may update this repository with more recent analyses as NIH RePORTER releases new data, so results from the current version may differ from the paper.

## Issues

Please report issues via the [issues page](https://github.com/mkiang/nih_disruptions/issues).

## About this repository

- **`./code`**: All code is in the `./code` folder and is designed to be run in numeric order. Each script has additional details in its header and in [`./code/README.md`](./code/README.md).
    - `01` parse the flagged-term list from the original PDF.
    - `02`-`04` pull and clean the NIH RePORTER records and grant text for Type 1, 2, and 5 (new, renewal, and noncompeting continuation) applications.
    - `05`-`06` pull and parse every application type to fill in other continuation types.
    - `07`-`09` build the at-risk continuation cohort, flag grants carrying flagged vocabulary, and create the analytic sample.
    - `10` fit the primary and alternative difference-in-differences models.
    - `11`-`16` run sensitivity analyses and other robustness checks.
    - `17`-`23` build the validation sample, generate the human-coding web app, run the six-model LLM panel, and measure classifier precision and reliability. **Script `22` reads the human labels, and the classifier deployed in `24`-`25` is chosen from its results — see the note below.**
    - `24`-`32` deploy the topic classifier and estimate the topic-gradient DiD and its sensitivities.
    - `33`-`34` estimate continuation issuance by Kaplan-Meier and late issuance by administering institute.
    - `35`-`47` generate the main figure and eFigures and render the tables.
    - `utils.R` contains shared utility functions, and `mk_nytimes.R` contains the shared figure theme.
    - `secrets_example.R` is a template for the optional, gitignored `secrets.R`, which lists strings to scrub from the LLM prompts in `20` and `25`.
    - **Additional** `90`-`93` verify API data pulls were complete and accurate (not required for replication).
    - *`50` and `53`-`55` build the state explorer web app (branch `state-explorer` only; see below), and `utils_state_app.R` holds its Table 1 builder. `code/_old/` holds the retired congressional district pull (`51`-`52`).*
- **`config.yml`**: Project-wide parameters.
- **`./data`**: Processed, analysis-ready data files (mostly parquets). See [`./data/README.md`](./data/README.md); the two grant-text files are not included (see [Data availability](#data-availability)).
- **`./data_raw`**: Raw, unprocessed data (e.g., API pulls). See [`./data_raw/README.md`](./data_raw/README.md) for details.
- **`./output`**: CSV representations of the figures and tables.
- **`./plots`**: Manuscript figures.
- **`./qmd`**: Code used to generate Tables and eTables.
- *__`./webapp`__: The state explorer web app (Quarto + Observable JS) and its JSON data (branch `state-explorer` only).*
- **`./topic_validation`**: Self-contained workspace for the human flag-precision and topic validation. Script `18` writes the coding web app here (`validation_app.html`). Human coders follow [`./topic_validation/README.md`](./topic_validation/README.md) and put their exported label CSVs in `./topic_validation/labels/exports/`.

### Human validation is a *required* step in the middle of the pipeline

The pipeline **does not run start-to-finish unattended**. Script `18` builds a self-contained web app (`topic_validation/validation_app.html`) that human coders open in a browser to label a validation sample of grants (on-topic / borderline / not-on-topic). Script `22` (classifier validation against the human labels) reads those labels, and the deployed topic classifier and the topic-gradient DiD downstream of it rest on its results, so a fresh run pauses after `18` until the coding is done.

[`./topic_validation/README.md`](./topic_validation/README.md) is the step-by-step guide: how to open and run the app, how to code and export, and **where each coder files their export** (`./topic_validation/labels/exports/`). Once the exports are in place, resume the pipeline at `19`.

### State explorer (branch `state-explorer`, not peer reviewed)

*This branch adds an unpeer-reviewed web app that breaks the paper's results down by state, at <https://mathewkiang.com/nih-delays/>. Scripts `50` and `53`-`55` attach each continuation's awardee-institution state (from the RePORTER cache) and award amount, fit one pooled model with state-specific difference-in-differences terms, and write the app's JSON to `./webapp/data/`. The app itself is a Quarto page with Observable JS (`./webapp/index.qmd`); render it with `quarto render webapp`. The `main` branch and the `at-publication` release are unchanged.*

### `./qmd` folder

Tables in the `./qmd` folder are rendered by running `code/47_render_tables.R` from the project root.

- **`01_table01_descriptives.qmd`**: Table 1 — cohort characteristics, flagged vs unflagged and by topic.
- **`02_table02_estimates.qmd`**: Table 2 — the two difference-in-differences estimates (flagged vocabulary; topic gradient).
- **`03_tableS01_flagged_terms.qmd`**: eTable 1 — the flagged-vocabulary term list.
- **`04_tableS02_classifier_validation.qmd`**: eTable 2 — LLM classifier metrics against the human reference.
- **`05_tableS03_confusion.qmd`**: eTable 3 — human-vs-classifier confusion matrices (3-way and binary).
- **`06_tableS04_gap_distribution.qmd`**: eTable 4 — continuation funding-gap distribution.
- **`07_tableS05_late_issuance.qmd`**: eTable 5 — late-issuance shares.
- **`08_tableS06_late_issuance_quarterly.qmd`**: eTable 6 — late-issuance shares, quarterly.
- **`09_tableS07_spec_ladder.qmd`**: eTable 7 — flagged-DiD specification ladder.
- **`10_tableS08_sensitivity.qmd`**: eTable 8 — flagged-DiD sensitivity (anchor / exposure / clustering).
- **`11_tableS09_ic_variation.qmd`**: eTable 9 — grants, flagged share, and delayed issuance by institute.

## Authors

- [Mathew V. Kiang](https://mathewkiang.com) (![GitHub](http://i.imgur.com/9I6NRUm.png): [mkiang](https://github.com/mkiang)) — Department of Epidemiology and Population Health, Stanford University School of Medicine
- Alexander C. Tsai — Center for Global Health and Mongan Institute, Massachusetts General Hospital

## Acknowledgements

Anthropic's Claude (Opus 4.8) was used in this project to:

- Create a web app for human authors to validate data in a standardized format.
- Reformat code into a consistent style across files and consolidate shared helpers into `utils.R`.
- Add `{roxygen2}` documentation to shared functions.
- Debug API requests and verify JSON objects.
- Improve the `README` files (in the project root, `./code`, `./data`, `./data_raw`, and elsewhere).
- Miscellaneous non-analytic operations (renaming and renumbering files, verifying the pipeline reproduces).

The six-model large-language-model panel used to select and validate the topic classifier is a direct methodological component of the analysis and is described in the manuscript's Methods and eMethods. Claude Sonnet 5, the selected classifier, labeled the flagged grants (9 of 13,842 were resolved by a three-model majority fallback). This is separate from the code assistance above.

## Notes on reproducibility

### Data availability

All data used in this project are publicly available. The raw files (with query URLs and access dates) are documented in [`./data_raw/README.md`](./data_raw/README.md):

- **Award records and grant text**: [NIH RePORTER API v2](https://api.reporter.nih.gov/), the single source of award-level records and title/abstract/index-term text (pulled in `02`, floored at FY2012). An independently sharded re-pull and the RePORTER annual bulk project files are used only for verification.
- **Flagged vocabulary**: the "disfavored" term list published by *Nature* (accessed 2026-07-05), parsed in `01`.

The raw RePORTER cache in `./data_raw/` and two derived files, `data/grant_text.parquet` and `data/grant_text_segments.parquet` (~3 GB combined, over GitHub's file-size limit), are not included here. They are archived, with the raw LLM outputs and the verification pulls, in the Stanford Digital Repository ([doi:10.25740/pf112vj2025](https://doi.org/10.25740/pf112vj2025)), whose README explains how to merge them into this repository. Script `03` rebuilds the two text files from the cached RePORTER slices; re-running `02` pulls a newer snapshot of a live database and will not match the paper exactly. Every other analysis file is included, so scripts `10`-`47` run from this repository except `20` and `25` (which call the LLM command-line tools) and `33` and `36` (which need `grant_text_segments.parquet`). Scripts `17`, `19`, and `24` exit early because their frozen outputs are included.

### Computational requirements

This pipeline should be able to run on any modern laptop. Notably, adjustments will need to be made for the API calls to Anthropic/OpenAI. We used an enterprise account and the CLIs, but other pathways are possible.

### Package management

This project uses the [`{tidyverse}`](https://www.tidyverse.org/) packages together with [`{arrow}`](https://arrow.apache.org/docs/r/) and [`{duckdb}`](https://r.duckdb.org/) for on-disk data, [`{fixest}`](https://lrberge.github.io/fixest/) for the difference-in-differences models, [`{survival}`](https://cran.r-project.org/package=survival) for the Kaplan-Meier analysis, [`{httr2}`](https://httr2.r-lib.org/) for the API pulls, [`{mirai}`](https://mirai.r-lib.org/) for parallelization, and [`{config}`](https://cran.r-project.org/package=config), [`{fs}`](https://cran.r-project.org/package=fs), and [`{here}`](https://here.r-lib.org/) for project management. Run `renv::restore()` to install the pinned package versions.

### Session info

```r
> sessioninfo::session_info()
─ Session info ───────────────────────────────────────────────────────────────
 setting  value
 version  R version 4.5.2 (2025-10-31)
 os       macOS Tahoe 26.6.2
 system   aarch64, darwin20
 ui       X11
 language (EN)
 collate  en_US.UTF-8
 ctype    en_US.UTF-8
 tz       America/Los_Angeles
 date     2026-09-10
 pandoc   3.10.1 @ /opt/homebrew/bin/ (via rmarkdown)
 quarto   1.9.32 @ /usr/local/bin/quarto

─ Packages ───────────────────────────────────────────────────────────────────
 ! package      * version    date (UTC) lib source
 P arrow        * 25.0.0     2026-07-16 [?] CRAN (R 4.5.2)
 P assertthat     0.2.1      2019-03-21 [?] CRAN (R 4.5.0)
 P backports      1.5.1      2026-04-03 [?] CRAN (R 4.5.2)
 P binom        * 1.1-2      2026-07-07 [?] CRAN (R 4.5.2)
 P bit            4.6.0      2025-03-06 [?] CRAN (R 4.5.0)
 P bit64          4.8.2      2026-05-19 [?] CRAN (R 4.5.2)
 P broom        * 1.0.13     2026-05-14 [?] CRAN (R 4.5.2)
 P carrier      * 0.3.0.4    2025-09-11 [?] CRAN (R 4.5.0)
 P cli            3.6.6      2026-04-09 [?] CRAN (R 4.5.2)
 P config       * 0.3.2      2023-08-30 [?] CRAN (R 4.5.0)
 P DBI          * 1.3.0      2026-02-25 [?] CRAN (R 4.5.2)
 P digest       * 0.6.39     2025-11-19 [?] CRAN (R 4.5.1)
 P dplyr        * 1.2.1      2026-04-03 [?] CRAN (R 4.5.2)
 P dreamerr       1.5.0      2025-04-18 [?] CRAN (R 4.5.0)
 P duckdb       * 1.5.4.3    2026-07-10 [?] CRAN (R 4.5.2)
 P evaluate       1.0.5      2025-08-27 [?] CRAN (R 4.5.0)
 P farver         2.1.2      2024-05-13 [?] CRAN (R 4.5.0)
 P fastmap        1.2.0      2024-05-15 [?] CRAN (R 4.5.0)
 P fixest       * 0.14.2     2026-06-26 [?] CRAN (R 4.5.2)
 P forcats      * 1.0.1      2025-09-25 [?] CRAN (R 4.5.0)
 P Formula        1.2-5      2023-02-24 [?] CRAN (R 4.5.0)
 P fs           * 2.1.0      2026-04-18 [?] CRAN (R 4.5.2)
 P generics       0.1.4      2025-05-09 [?] CRAN (R 4.5.0)
 P ggplot2      * 4.0.3      2026-04-22 [?] CRAN (R 4.5.2)
 P ggsci        * 5.1.0      2026-06-26 [?] CRAN (R 4.5.2)
 P glue           1.8.1      2026-04-17 [?] CRAN (R 4.5.2)
 P gt           * 1.3.0      2026-01-22 [?] CRAN (R 4.5.2)
 P gtable         0.3.6      2024-10-25 [?] CRAN (R 4.5.0)
 P here         * 1.0.2      2025-09-15 [?] CRAN (R 4.5.0)
 P hms            1.1.4      2025-10-17 [?] CRAN (R 4.5.0)
 P htmltools      0.5.9      2025-12-04 [?] CRAN (R 4.5.2)
 P httr2        * 1.3.0      2026-07-13 [?] CRAN (R 4.5.2)
 P irr          * 0.85       2026-06-17 [?] CRAN (R 4.5.2)
 P knitr        * 1.51       2025-12-20 [?] CRAN (R 4.5.2)
 P lattice        0.22-7     2025-04-02 [?] CRAN (R 4.5.2)
 P lifecycle      1.0.5      2026-01-08 [?] CRAN (R 4.5.2)
 P lpSolve      * 5.6.23     2024-12-14 [?] CRAN (R 4.5.0)
 P lubridate    * 1.9.5      2026-02-04 [?] CRAN (R 4.5.2)
 P magrittr       2.0.5      2026-04-04 [?] CRAN (R 4.5.2)
 P Matrix         1.7-4      2025-08-28 [?] CRAN (R 4.5.2)
 P mirai        * 2.7.2      2026-07-20 [?] CRAN (R 4.5.2)
 P nanonext       1.10.1     2026-07-09 [?] CRAN (R 4.5.2)
 P nlme           3.1-168    2025-03-31 [?] CRAN (R 4.5.2)
 P numDeriv       2016.8-1.1 2019-06-06 [?] CRAN (R 4.5.0)
 P otel           0.2.0      2025-08-29 [?] CRAN (R 4.5.0)
 P patchwork    * 1.3.2      2025-08-25 [?] CRAN (R 4.5.0)
 P pillar         1.11.1     2025-09-17 [?] CRAN (R 4.5.0)
 P pkgconfig      2.0.3      2019-09-22 [?] CRAN (R 4.5.0)
 P purrr        * 1.2.2      2026-04-10 [?] CRAN (R 4.5.2)
 P R6             2.6.1      2025-02-15 [?] CRAN (R 4.5.0)
 P RColorBrewer   1.1-3      2022-04-03 [?] CRAN (R 4.5.0)
 P Rcpp           1.1.2      2026-07-05 [?] CRAN (R 4.5.2)
 P readr        * 2.2.0      2026-02-19 [?] CRAN (R 4.5.2)
   renv           1.2.3      2026-05-16 [1] CRAN (R 4.5.2)
 P rlang          1.3.0      2026-07-05 [?] CRAN (R 4.5.2)
 P rmarkdown      2.31       2026-03-26 [?] CRAN (R 4.5.2)
 P rprojroot      2.1.1      2025-08-26 [?] CRAN (R 4.5.0)
 P rstudioapi     0.19.0     2026-06-11 [?] CRAN (R 4.5.2)
 P S7             0.2.2      2026-04-22 [?] CRAN (R 4.5.2)
 P sandwich       3.1-2      2026-07-12 [?] CRAN (R 4.5.2)
 P scales       * 1.4.0      2025-04-24 [?] CRAN (R 4.5.0)
 P sessioninfo    1.2.4      2026-06-04 [?] CRAN (R 4.5.2)
 P stringi        1.8.7      2025-03-27 [?] CRAN (R 4.5.0)
 P stringmagic    1.2.0      2025-04-18 [?] CRAN (R 4.5.0)
 P stringr      * 1.6.0      2025-11-04 [?] CRAN (R 4.5.0)
 P survival     * 3.8-6      2026-01-16 [?] CRAN (R 4.5.2)
 P systemfonts    1.3.2      2026-03-05 [?] CRAN (R 4.5.2)
 P textshaping    1.0.5      2026-03-06 [?] CRAN (R 4.5.2)
 P tibble       * 3.3.1      2026-01-11 [?] CRAN (R 4.5.2)
 P tidyr        * 1.3.2      2025-12-19 [?] CRAN (R 4.5.2)
 P tidyselect     1.2.1      2024-03-11 [?] CRAN (R 4.5.0)
 P tidyverse    * 2.0.0      2023-02-22 [?] CRAN (R 4.5.0)
 P timechange     0.4.0      2026-01-29 [?] CRAN (R 4.5.2)
 P tzdb           0.5.0      2025-03-15 [?] CRAN (R 4.5.0)
 P vctrs          0.7.3      2026-04-11 [?] CRAN (R 4.5.2)
 P viridisLite    0.4.3      2026-02-04 [?] CRAN (R 4.5.2)
 P withr          3.0.3      2026-06-19 [?] CRAN (R 4.5.2)
 P xfun           0.60       2026-07-09 [?] CRAN (R 4.5.2)
 P xml2           1.6.0      2026-06-22 [?] CRAN (R 4.5.2)
 P yaml           2.3.12     2025-12-10 [?] CRAN (R 4.5.2)
 P zoo            1.8-15     2025-12-15 [?] CRAN (R 4.5.2)

 * ── Packages attached to the search path.
 P ── Loaded and on-disk path mismatch.

──────────────────────────────────────────────────────────────────────────────
```
