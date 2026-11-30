# Revision analysis

Re-analysis for the revision of the manuscript "The more news sources, the better for democracy?".
This folder is the current pipeline. The scripts in the repository root (`Full_pipeline_diversity_github.R`,
`Model_generation.R`, `Model_comparisons.R`) are the original analysis and are kept for reference only.

> No data, participant-level output or access details are stored in this repository. Server names, user names,
> passwords and file paths are placeholders in `<ANGLE BRACKETS>`. Fill them in locally and do not commit them.
> Outputs go to `revision_analysis/output/` (git-ignored). Check them before sharing.

## Run order
Run from the repository root. Each script lists what it needs in its first lines.

| Step | Script | What it does | Needs |
|---|---|---|---|
| 0 | `00_import_clean_survey.R` | Re-imports and cleans the survey, saves `survey_data_v2.Rds` outside the repository | `con_survey`, your `SQL_query_function` |
| 1 | `00b_get_tracking_data.R` | Downloads the qualifying visits (at least 3 active seconds), builds the participant x outlet matrix and traits, saves them outside the repository | database access (placeholders), domain list, domain attributes |
| 2 | `01_prepare_data.R` | Rao scores (own implementation, `rao_own.R`), joins survey and tracking data, builds `analysis_data` | steps 0 and 1, `total_tracking_activity_0_total_june2025`, `mapping_consolidated` |
| 3 | `02_alt_diversity_measures.R` | Shannon, Gini-Simpson, outlet count, news-type-only and ideology-only Rao, correlations | `analysis_data` |
| 4 | `03_main_models.R` | Models M0 to M3 and the diversity-only model, nested tests, contrasts, fitted curves | `analysis_data` |
| 5 | `04_wave_and_robustness.R` | Wave checks, extra controls, alternative measures, coverage restrictions, minimum-visits sensitivity | `analysis_data`, `comm_all` |
| 6 | `05_descriptives_and_figures.R` | Table 2, figures, news-type distribution, device types | `analysis_data` (+ `comm_all` for the figure) |
| 7 | `06_scraping_coverage.R` | Scraping retrieval by outlet type (appendix table) | database access (placeholders), `CLEANED` |
| 8 | `07_text_statistics.R` | Collects the statistics quoted in the text | outputs of the steps above |
| 9 | `08_export_replication_table.R` | Builds the replication table (below) from the full pipeline | steps 0 to 2 (`comm_all`, `traits_mat`, ...), `REPLICATION_SALT`, `REPLICATION_OUT` |

Helpers: `helpers.R` (shared settings and functions), `rao_own.R` (Rao's quadratic entropy), `run_logged.R`
(saves what a script prints to `output/log_<script>.txt`).

```r
source("revision_analysis/run_logged.R")
run_logged("revision_analysis/00b_get_tracking_data.R")
run_logged("revision_analysis/01_prepare_data.R")
run_logged("revision_analysis/02_alt_diversity_measures.R")
run_logged("revision_analysis/03_main_models.R")
run_logged("revision_analysis/04_wave_and_robustness.R")
run_logged("revision_analysis/05_descriptives_and_figures.R")
run_logged("revision_analysis/06_scraping_coverage.R")
run_logged("revision_analysis/07_text_statistics.R")
```
Packages: dplyr, tidyr, tibble, splines, ggplot2, sandwich, lmtest, data.table, DBI, RPostgres, SYNCSA (only for the optional check
of the own Rao implementation).

## Replication materials: one table, scripts 03 to 05
Scripts `03`, `04` and `05` read **only one file**, the replication table (`replication_data.csv`, one row per
participant, columns listed in `replication_data_dictionary.csv`). It is a reduced version of `analysis_data` that holds
only the variables used in the models, no raw survey items, no dates or birth year, and **one hashed id** instead of the
original ids. It contains every participant with at least one qualifying visit and complete data; the main analysis keeps
those with more than 30 visits (`n_visits > 30`) and the minimum-visits analysis uses the rest. Standardised variables
are computed inside the scripts (`load_replication_data()` in `helpers.R`), within each sample.

* Authors: run `08_export_replication_table.R` after steps 0 to 2 (set `REPLICATION_SALT`, keep it private, and
  `REPLICATION_OUT`, a path outside the repository). The table is **not** committed (`.gitignore`).
* Replication: put `replication_data.csv` anywhere and set `REPLICATION_DATA` to its path, then run `03`, `04` and `05` from
  the repository root. Packages: dplyr, splines, ggplot2, sandwich, lmtest.
* Needs the raw data, so not part of the table-only replication: `00` to `02`, `06`, `07`, and Figure 4 and the device shares in `05`
  (they are skipped automatically).

## Important correction: which items make up internal efficacy
`poleffic1` is an **external** efficacy item ("how much does the political system give people like
you a say"). The old code defined `Internal = poleffic1 + poleffic2`, which mixes an external and an
internal item. `00_import_clean_survey.R` defines `Internal = poleffic2 + poleffic4` (to be verified
against the codebook wording of the two items), drops External, and shifts the raw 1-11 codes to 0-10
(so Internal runs 0-20). **All earlier results (Table 1 etc.) used the old outcome and must be re-run.**

## 3-second threshold (new)
A visit now counts if it lasted at least **3 active seconds** (original analysis: 2). `00b_get_tracking_data.R`
downloads the visits with this threshold (no minimum number of visits: `comm_all` holds everyone with at least one visit; script 01 applies the main rule of more than 30) (server access and file paths are placeholders to fill in; the password is
read from an environment variable), builds `comm` and `traits_mat`, tags `comm` with the threshold and saves them
outside the repository. `01_prepare_data.R` stops if `comm` does not carry the 3-second tag, so old 2-second objects
cannot be reused by mistake. Before step 2, start from a clean session (`rm(list = ls())`) and keep only what 01 needs:
`total_tracking_activity_0_total_june2025` and `mapping_consolidated`.
`unique_days` comes from `total_tracking_activity_0_total_june2025`; check whether that file was built with the
2-second filter (see the comment in 00b).

## What changed and why
| Reviewer comment | Change |
|---|---|
| (1) hypotheses vs results | One primary model sequence: M0 controls, M1 linear, M2 quadratic (tests the inverted U directly, with turning point), M3 natural spline (flexible check). One pre-specified estimand: predicted efficacy at the 90th vs the 10th percentile of diversity. |
| (10) spline interpretation | Results are read from the fitted curve and contrasts with HC3 CIs (`fitted_curves.png`, `contrasts.csv`), never from individual spline coefficients. The model equation is written in `03_main_models.R`. |
| (12) spline vs linear | Nested F-tests, AIC, BIC and repeated 10-fold cross-validated RMSE for all models (`model_comparison.csv`, `nested_tests.csv`); sensitivity to spline df 2 to 6. |
| (9) wave and timing | A wave dummy (W4 vs W1) is included in every model. Efficacy is treated as stable over time, so there are **no** wave-specific models, no diversity x wave interaction and no timing-based restriction of the tracking data. Only about 6% of the sample (44 of 742 with efficacy data) answered in wave 4. `wave_dummy_check.csv` shows whether adding the dummy changes the diversity estimate. The inter-item correlation of the two efficacy items is printed by script 03. |
| (3), (7) what the measure captures | Shannon, Gini-Simpson, number of outlets, and Rao split into news-type-only and ideology-only versions; joint models and Rao controlling for Shannon plus outlet count (`alternative_measures.csv`). |
| Minimum visits | Section E of script 04 repeats the main model with participants needing at least 1, more than 10, or more than 30 (main analysis) qualifying visits (`min_visits_sensitivity.csv`); needs `comm_all` from 00b. |
| Device types | `00b` saves which device types (`mode`) each participant supplied (`device_modes.rds`, outside the repository); `05` writes the shares of desktop only / mobile only / both, for all tracked visits and for the political news visits, to `output/device_supply.csv` (counts and percentages only). |
| Reviewer: diversity-only model | Script 03 adds `M_diversity_only` (Internal ~ Rao, no controls) to the model comparison and coefficient csv files. |
| Appendix tables B and C | Script 04 (section D) writes full M0 to M3 tables for the 50- and 150-day subsamples (`coverage_models_coefficients.csv`, `coverage_models_fit.csv`). |
| Dahlke et al. (2025): retrieval by outlet type | Script 06 reports, for the visits of the analysis participants, domains / visits by outlet type that are in the scraping list, in the content database and classified political (`scraping_coverage_by_outlet_type.csv`). Needs the CLEANED url list (path placeholder) and a connection to the tracking server. |
| Statistics quoted in the text | Script 07 collects the numbers quoted in the Methods, footnotes and appendix (diversity score quantiles, share of visits and outlets coded left/right, participants without ideological variation, correlation with the news-type-only score, domain counts, answer patterns of the two efficacy items) in `text_statistics.csv`. |
| Forking paths | The three "samples" become coverage restrictions in an appendix-style table (`coverage_restrictions.csv`) instead of choosing the best-performing sample. |

## Things in the existing code worth checking
1. **`age` looks like birth year** (e.g. 1958 in `head(full_data_sample)`). The original models standardise
   it as is, so the "Age" coefficient (+0.44) would then mean *later birth year = higher efficacy*, i.e. the
   opposite of an age effect. `01_prepare_data.R` converts it to age in years when all values exceed 1900.
2. **`log_unique_days` is the log of the number of unique tracking days**, but the manuscript and Table 1
   call it "log of total visits". `02_alt_diversity_measures.R` adds true visit counts and outlet counts.
3. **Wave is not in any model** in the original scripts (added here as a dummy; see above).
4. **The 2-second visit filter** mentioned in the manuscript does not appear in these scripts.
5. The Orientation dummies use `Center` as the reference level, so Left vs Right is twice as far apart
   (two columns differ) as Center vs Left or Right (one column). State this in the Methods or change the coding.
6. `social_freq` and `socialmedia_freq` are assumed to be interpersonal political talk and social media use,
   inferred from the column names. Check the questionnaire.

## Saving the output so it can be shared
Run a script with `run_logged()` instead of `source()`; it saves everything the script prints to
`revision_analysis/output/log_<script>.txt` (and the package versions, e.g. of SYNCSA):

```r
source("revision_analysis/run_logged.R")
run_logged("revision_analysis/01_prepare_data.R")
run_logged("revision_analysis/03_main_models.R")
run_logged("revision_analysis/04_wave_and_robustness.R")
run_logged("revision_analysis/05_descriptives_and_figures.R")   # Table 2, Figure 1
run_logged("revision_analysis/06_scraping_coverage.R")           # scraping coverage by outlet type (appendix table)
run_logged("revision_analysis/07_text_statistics.R")             # descriptive statistics quoted in the text and footnotes
```
The csv tables the scripts write (model comparison, coefficients of all models, contrasts, robustness) are in the same
output folder. No data set is saved. Check the files before sharing them.
