# `data_raw/`

AI Use: This `README` was generated using Claude Opus 4.8.

Cached raw API pulls and source assets. Only the pull and LLM scripts (`02`, `05`, `20`, `25`, `90`, `92`)
write here; `02` re-downloads the most recent month and otherwise skips cached slices. The RePORTER text
pull and the LLM coding directories cannot be reproduced — the live database has churned since the
extract, and the panel cost real money. A verification re-pull writes a new dated directory rather than
touching an existing one.

Only this `README` and `flagged_terms/` are in the GitHub repository. The other folders below are archived
in the [Stanford Digital Repository deposit](https://doi.org/10.25740/pf112vj2025), whose README explains
how to merge them into the repository.

## `reporter_text/`
The NIH RePORTER v2 pull — one file per (award-notice month x award type), FY2012 to the pull date, with
dates, amounts, IC, and title/abstract/index-term/program-officer text. Queried from
<https://api.reporter.nih.gov/v2/projects/search> (`REPORTER_API` in `code/utils.R`). Pulled
2026-08-27. (`gitignore`d)

## `flagged_terms/`
`52836226.pdf` — the flagged ("disfavored") vocabulary, a Nature magazine asset. Accessed 2026-07-05 from
<https://media.nature.com/original/magazine-assets/d41586-026-01924-8/52836226>, linked from the Nature
News article "Inside the new political screening that's stalling NIH grants"
(<https://www.nature.com/articles/d41586-026-01924-8>). The PDF is Nature's and is included for
replication only; it is not covered by this repository's CC BY 4.0 license.

## `reporter_text_verify_20260826/`
An independently sharded second copy of the record set (fiscal year x IC x subproject status), used to
verify the primary pull record by record. Same endpoint as `reporter_text/`; pulled 2026-08-26.
(`gitignore`d)

## `exporter_verify_20260827/`
The RePORTER annual bulk project files, one zipped CSV per closed fiscal year, published through a
channel independent of the paginated API. Downloaded 2026-08-27 from
`https://reporter.nih.gov/exporter/projects/download/<FY>`. (`gitignore`d)

## `reporter_alltype_20260827/`
A superseded first pass at the unrestricted-type query, limited to the grants whose continuation looked
missing. Selecting on the outcome that way would have coded an on-time excluded-type continuation as
late, so the full-cohort pull below replaced it. Retained as a record of the superseded pull; no script
reads it. Pulled 2026-08-27. (`gitignore`d)

## `reporter_alltype_full_20260827/`
Every award segment of every application type for each grant in the analytic cohort, so a continuation
funded as an excluded type is observed rather than read as never made. Same endpoint as
`reporter_text/`; pulled 2026-08-27. (`gitignore`d)

## `llm_coding/`
Raw per-model outputs of the six-model reliability panel, coded 2026-07-06 to 2026-07-08 through the
`claude` and `codex` CLIs. (`gitignore`d)

## `llm_coding_full/`
Raw outputs of the full Sonnet-classifier deployment. `partial_frozen20260708.csv` holds the consolidated
labels from the initial run (13,814 grants, coded 2026-07-01 to 2026-07-08); no current script writes
it, but `25` reads it. The worker files `partial_w0.csv`-`partial_w2.csv` (coded 2026-07-08 to
2026-08-27) add the 28 grants that entered the cohort later. (`gitignore`d)

## `reporter_congdist_20261216/`
*The congressional district of the awardee institution for each analytic continuation segment, as reported by NIH RePORTER (`CongDist`). RePORTER gives the institution's current district for every record, including older ones, so a re-pull returns a newer district vintage. Written by `code/_old/51_pull_cong_dist.R` for a congressional district view that was dropped from the state explorer; no current script reads it. Same endpoint as `reporter_text/`; pulled 2026-12-16. (`gitignore`d)*
